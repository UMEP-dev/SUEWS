"""User-facing YAML migration journeys, including missing and stale artefacts.

The current guide targets the installed schema. Explicit dev12 endpoints below
are archived compatibility checks, not recommendations for a new user. The
unknown-origin policy now refuses ambiguous/unrecognised unsigned inputs;
it no longer treats every unsigned input as a successful no-op.
"""

from copy import deepcopy
import hashlib
import json
from pathlib import Path

import pytest
import yaml

pytestmark = [
    pytest.mark.native,
    pytest.mark.e2e,
    pytest.mark.os_compat,
    pytest.mark.cfg,
    pytest.mark.contract("C-MIGRATE", "C-VALID", "C-SCHEMA"),
]

DEV11 = "2026.6.dev11"
DEV12 = "2026.6.dev12"


def _read(path):
    return yaml.safe_load(path.read_text(encoding="utf-8"))


def _write(path, document):
    path.write_text(yaml.safe_dump(document, sort_keys=False), encoding="utf-8")


def _envelope(result):
    assert result.returncode == 0, result.stdout + result.stderr
    data = json.loads(result.stdout)
    assert data["status"] != "error", data
    assert not data["errors"], data
    return data


def _validate(journey, workspace, path, *, schema=None):
    before = journey.snapshot(workspace)
    args = ["validate", "--dry-run", path.name, "--format", "json"]
    if schema is not None:
        args += ["--schema-version", schema]
    envelope = _envelope(journey.run_cli(args, cwd=workspace))
    result = envelope["data"]
    assert result["is_valid"] is True, envelope
    assert len(result["files"]) == 1, envelope
    assert Path(result["files"][0]["file"]).name == path.name, envelope
    assert result["files"][0]["valid"] is True, envelope
    assert result["files"][0]["error_count"] == 0, envelope
    # An archived schema checks only the saved structure. The default
    # validator can migrate the same file in memory and declare it runnable.
    assert result["schema_version"] == schema, envelope
    historical = schema is not None and schema != journey.schema_version
    expected = "partial" if historical else "config_runnable"
    assert result["verdict"] == expected, envelope
    assert result["files"][0]["verdict"] == expected, envelope
    assert journey.snapshot(workspace) == before, "Dry-run validation wrote a file"


def _assert_fresh_copy(before, after, output_name):
    """File existence is not proof that this invocation produced a result."""
    assert output_name not in before, f"{output_name} existed before migration"
    assert output_name in after, f"{output_name} was not created by migration"
    assert set(after) - set(before) == {output_name}, "Unexpected migration artefacts"
    assert all(after[name] == content for name, content in before.items()), (
        "Migration changed an existing file"
    )


def _routing(document, surface):
    return document["sites"][0]["properties"]["land_cover"][surface]["waterdist"]


def _assert_routing_preserved(source, migrated):
    """Check the documented physical partition, including legitimate zeros."""
    assert migrated["name"] == source["name"]
    assert len(migrated["sites"]) == len(source["sites"])
    assert migrated["sites"][0]["gridiv"] == source["sites"][0]["gridiv"]
    assert migrated["sites"][0]["name"] == source["sites"][0]["name"]
    for surface in ("paved", "bldgs"):
        expected = deepcopy(_routing(source, surface))
        assert expected.pop("to_soilstore")["value"] == 0
        actual = _routing(migrated, surface)
        assert actual == expected, (
            f"{surface}: a supplied routing value/reference changed"
        )
        fractions = [
            item["value"] if isinstance(item, dict) else item
            for item in actual.values()
        ]
        assert all(0.0 <= value <= 1.0 for value in fractions)
        # Dimensionless fractions; arithmetic round-off only, not observed flux uncertainty.
        assert sum(fractions) == pytest.approx(1.0, rel=0.0, abs=1e-12)
        assert actual["to_runoff"] == _routing(source, surface)["to_runoff"]
        assert "to_soilstore" not in actual


@pytest.fixture
def migration_workspace(tmp_path, journey):
    workspace = tmp_path / "migration-user"
    workspace.mkdir()
    assert journey.repo_root.resolve() not in workspace.resolve().parents
    return workspace


@pytest.fixture
def dev11_document(journey):
    fixture = journey.repo_root / "test/fixtures/user_journeys/sample-dev11.yml"
    record = json.loads(
        fixture.with_suffix(".provenance.json").read_text(encoding="utf-8")
    )
    data = fixture.read_bytes()
    assert len(data) == record["size_bytes"]
    assert hashlib.sha256(data).hexdigest() == record["sha256"]
    assert (
        hashlib.sha1(f"blob {len(data)}\0".encode() + data).hexdigest()
        == record["git_blob_sha1"]
    )
    document = yaml.safe_load(data)
    assert document["schema_version"] == DEV11
    # These are controlled legacy entries from the documented routing example.
    # The historical sample itself already omitted these unused destinations.
    for surface in ("paved", "bldgs"):
        routing = _routing(document, surface)
        assert "to_soilstore" not in routing
        routing["to_soilstore"] = {
            "value": 0.0,
            "ref": {"desc": "Unused legacy destination from a routing table"},
        }
        routing["to_runoff"]["ref"] = {
            "desc": "User-supplied runoff fraction; preserve"
        }
    return document


@pytest.fixture
def installed_sample(journey, migration_workspace):
    """Read the public sample from the selected installation."""
    script = """
from importlib.resources import files
from pathlib import Path
resource = files('supy') / 'sample_data' / 'sample_config.yml'
Path('site.yml').write_bytes(resource.read_bytes())
"""
    result = journey.run_python(script, cwd=migration_workspace)
    assert result.returncode == 0, result.stdout + result.stderr
    source = migration_workspace / "site.yml"
    document = _read(source)
    # The session preflight pins the sample and schema to the reviewed manifest.
    assert document["schema_version"] == journey.schema_version
    return source, document


@pytest.fixture
def normalised_current(journey, migration_workspace, installed_sample):
    """Obtain a true no-op input through the first public, same-schema migration.

    The packaged sample still supplies four integral day-of-year values as
    floats. A current schema tag alone therefore does not imply a no-op.
    """
    source, document = installed_sample
    output = source.with_suffix(".migrated.yml")
    before = journey.snapshot(migration_workspace)
    envelope = _envelope(
        journey.run_cli(
            ["schema", "migrate", source.name, "--format", "json"],
            cwd=migration_workspace,
        )
    )
    assert envelope["data"]["target_version"] == journey.schema_version
    assert envelope["data"]["results"][0]["status"] in {"success", "needs_review"}, (
        envelope
    )
    _assert_fresh_copy(before, journey.snapshot(migration_workspace), output.name)
    actual = _read(output)
    # Equality here deliberately compares scientific values: 1.0 and 1 are
    # equal. The following checks also prove the exact representation changes.
    assert actual == document, "Same-schema normalisation changed supplied values"
    expected = deepcopy(document)
    properties = expected["sites"][0]["properties"]
    for section, fields in (
        ("irrigation", ("ie_start", "ie_end")),
        ("anthropogenic_emissions", ("startdls", "enddls")),
    ):
        for field in fields:
            raw = properties[section][field]["value"]
            assert isinstance(raw, float) and raw.is_integer()
            properties[section][field]["value"] = int(raw)
    # JSON distinguishes 1.0 from 1, unlike Python mapping equality.
    assert json.dumps(actual, sort_keys=True) == json.dumps(expected, sort_keys=True)
    _validate(journey, migration_workspace, output)
    return output, actual


class TestYamlMigrationJourneys:
    """Four reader routes, with the original historical endpoints retained."""

    @staticmethod
    @pytest.mark.parametrize(
        "target", [None, DEV12], ids=["installed-target", "archived-dev12"]
    )
    def test_tagged_dev11_writes_and_validates_fresh_copy(
        journey, migration_workspace, dev11_document, target
    ):
        source = migration_workspace / "site.yml"
        output = migration_workspace / "site.migrated.yml"
        _write(source, dev11_document)
        before = journey.snapshot(migration_workspace)
        args = ["schema", "migrate", source.name, "--format", "json"]
        if target is not None:
            args += ["--target-version", target]

        preview = _envelope(
            journey.run_cli([*args, "--dry-run"], cwd=migration_workspace)
        )
        assert preview["data"]["results"][0]["status"] == "would_migrate", preview
        assert journey.snapshot(migration_workspace) == before

        migrated = _envelope(journey.run_cli(args, cwd=migration_workspace))
        _assert_fresh_copy(before, journey.snapshot(migration_workspace), output.name)
        row = migrated["data"]["results"][0]
        # The guide explicitly allows "Needs review" after writing. The next
        # public validation step, not this migration summary, decides validity.
        assert row["status"] in {"success", "needs_review"}, migrated
        assert Path(row["source_path"]).name == source.name, migrated
        actual = _read(output)
        expected_target = target if target is not None else journey.schema_version
        assert actual["schema_version"] == expected_target
        assert migrated["data"]["target_version"] == expected_target
        _assert_routing_preserved(dev11_document, actual)
        _validate(journey, migration_workspace, output, schema=target)
        if target is not None:
            # A historical structural verdict is only "partial". Also follow
            # the current public loader/validator through in-memory migration.
            _validate(journey, migration_workspace, output)
            # dev11 -> dev12 owns only the documented routing delta and label.
            expected = deepcopy(dev11_document)
            expected["schema_version"] = DEV12
            for surface in ("paved", "bldgs"):
                del _routing(expected, surface)["to_soilstore"]
            assert actual == expected

    @staticmethod
    def test_unsigned_known_dev11_converts_with_recorded_source(
        journey, migration_workspace, dev11_document
    ):
        source = migration_workspace / "site.yml"
        output = migration_workspace / "site.migrated.yml"
        document = deepcopy(dev11_document)
        del document["schema_version"]
        _write(source, document)
        before = journey.snapshot(migration_workspace)

        result = journey.run_cli(
            ["convert", "-i", source.name, "-o", output.name, "--from", DEV11],
            cwd=migration_workspace,
        )
        assert result.returncode == 0, result.stdout + result.stderr
        _assert_fresh_copy(before, journey.snapshot(migration_workspace), output.name)
        actual = _read(output)
        assert actual["schema_version"] == journey.schema_version
        _assert_routing_preserved(dev11_document, actual)
        _validate(journey, migration_workspace, output)

    @staticmethod
    @pytest.mark.medium
    def test_unsigned_unknown_origin_is_inspected_and_validated_in_place(
        journey, migration_workspace, installed_sample
    ):
        source, document = installed_sample
        current = document.pop("schema_version")
        _write(source, document)
        before = journey.snapshot(migration_workspace)
        # Explicitly check that this case has no inferable release. A changed
        # sample/classifier must make this test stale, not silently change its path.
        proof = journey.run_python(
            """
from pathlib import Path
import yaml
from supy.data_model.configuration import SchemaMigrator
from supy.util.converter.yaml_upgrade import YamlUpgradeError
document = yaml.safe_load(Path('site.yml').read_text(encoding='utf-8'))
try:
    inferred = SchemaMigrator().resolve_source(document)
except YamlUpgradeError as exc:
    assert 'Cannot resolve configuration' in str(exc), str(exc)
    assert '--from' in str(exc), str(exc)
else:
    raise AssertionError(f'Unknown-origin fixture now resolves to {inferred}; review its provenance')
""",
            cwd=migration_workspace,
        )
        assert proof.returncode == 0, proof.stdout + proof.stderr
        inspected = _envelope(
            journey.run_cli(
                ["inspect", source.name, "--format", "json"], cwd=migration_workspace
            )
        )
        assert inspected["data"]["schema_version"] == current
        assert inspected["data"]["sites"][0]["name"] == document["sites"][0]["name"]
        for surface in ("paved", "bldgs"):
            raw = document["sites"][0]["properties"]["land_cover"][surface]["sfr"]
            fraction = raw["value"] if isinstance(raw, dict) else raw
            assert inspected["data"]["surface_cover_fraction"][
                surface
            ] == pytest.approx(fraction)
            assert "to_soilstore" not in _routing(document, surface)
        _validate(journey, migration_workspace, source)

        refused = journey.run_cli(
            ["schema", "migrate", source.name, "--format", "json"],
            cwd=migration_workspace,
        )
        assert refused.returncode != 0, refused.stdout + refused.stderr
        envelope = json.loads(refused.stdout)
        assert envelope["status"] == "error", envelope
        messages = json.dumps(envelope["errors"])
        assert "Cannot resolve configuration" in messages, envelope
        assert "--from" in messages, envelope
        assert journey.snapshot(migration_workspace) == before
        assert not (migration_workspace / "site.migrated.yml").exists()

    @staticmethod
    def test_current_tagged_input_validates_and_repeated_migration_is_noop(
        journey, migration_workspace, normalised_current
    ):
        source, _ = normalised_current
        before = journey.snapshot(migration_workspace)
        _validate(journey, migration_workspace, source)
        for _ in range(2):
            envelope = _envelope(
                journey.run_cli(
                    ["schema", "migrate", source.name, "--format", "json"],
                    cwd=migration_workspace,
                )
            )
            assert envelope["data"]["results"][0]["status"] == "skipped", envelope
            assert journey.snapshot(migration_workspace) == before

    @staticmethod
    def test_archived_dev12_same_target_is_noop_but_default_upgrades(
        journey, migration_workspace, dev11_document
    ):
        # Build the historical endpoint through the public migrator, never by
        # relabelling today's sample as dev12. Its output was tested above.
        source = migration_workspace / "site.yml"
        _write(source, dev11_document)
        first = _envelope(
            journey.run_cli(
                [
                    "schema",
                    "migrate",
                    source.name,
                    "--target-version",
                    DEV12,
                    "--format",
                    "json",
                ],
                cwd=migration_workspace,
            )
        )
        assert first["data"]["results"][0]["status"] in {"success", "needs_review"}, (
            first
        )
        archived = migration_workspace / "site.migrated.yml"
        assert _read(archived)["schema_version"] == DEV12
        before = journey.snapshot(migration_workspace)
        _validate(journey, migration_workspace, archived, schema=DEV12)
        same = _envelope(
            journey.run_cli(
                [
                    "schema",
                    "migrate",
                    archived.name,
                    "--target-version",
                    DEV12,
                    "--format",
                    "json",
                ],
                cwd=migration_workspace,
            )
        )
        assert same["data"]["results"][0]["status"] == "skipped", same
        assert journey.snapshot(migration_workspace) == before
        upgraded = _envelope(
            journey.run_cli(
                ["schema", "migrate", archived.name, "--format", "json"],
                cwd=migration_workspace,
            )
        )
        output = migration_workspace / "site.migrated.migrated.yml"
        _assert_fresh_copy(before, journey.snapshot(migration_workspace), output.name)
        assert upgraded["data"]["results"][0]["status"] in {
            "success",
            "needs_review",
        }, upgraded
        assert _read(output)["schema_version"] == journey.schema_version
        assert upgraded["data"]["target_version"] == journey.schema_version
        _validate(journey, migration_workspace, output)


@pytest.mark.parametrize(
    "plant_stale", [False, True], ids=["missing-copy", "stale-valid-copy"]
)
def test_two_command_assumption_cannot_mistake_noop_for_new_migration(
    journey, migration_workspace, normalised_current, plant_stale
):
    """The old migrate-then-validate assumption fails on both directory states.

    Use today's same-version no-op to exercise the provenance failure. Replaying
    the old unsigned-input behaviour requires its historical wheel; today's
    classifier deliberately refuses that input instead. The retired ``-p C``
    option is not passed to the current validator.
    """
    source, document = normalised_current
    output = source.with_suffix(".migrated.yml")
    if plant_stale:
        unrelated = deepcopy(document)
        unrelated["name"] = "unrelated-older-run"
        unrelated["sites"][0]["name"] = "Unrelated older site"
        _write(output, unrelated)
        _validate(journey, migration_workspace, output)
        assert _read(output)["sites"][0]["name"] != document["sites"][0]["name"]
    before = journey.snapshot(migration_workspace)

    envelope = _envelope(
        journey.run_cli(
            ["schema", "migrate", source.name, "--format", "json"],
            cwd=migration_workspace,
        )
    )
    assert envelope["data"]["results"][0]["status"] == "skipped", envelope
    after = journey.snapshot(migration_workspace)
    assert after == before
    reason = (
        "existed before migration" if plant_stale else "was not created by migration"
    )
    with pytest.raises(AssertionError, match=reason):
        _assert_fresh_copy(before, after, output.name)

    # Diagnostic replay of the unsafe second instruction, not an accepted
    # journey step: validity can be true while provenance is demonstrably false.
    if plant_stale:
        _validate(journey, migration_workspace, output)
    else:
        missing = journey.run_cli(
            ["validate", "--dry-run", output.name, "--format", "json"],
            cwd=migration_workspace,
        )
        assert missing.returncode != 0, missing.stdout + missing.stderr
        assert output.name in missing.stdout + missing.stderr
    assert journey.snapshot(migration_workspace) == before
