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

# The commands of the section on water routing in transition_guide.rst.
# test_user_journey_inventory.py compares the four routes there with them.
MIGRATE = "suews schema migrate {}"
CONVERT = "suews convert -i site.yml -o site.migrated.yml --from 2026.6.dev11"
VALIDATE = "suews validate --dry-run {} --format json"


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


def _run(journey, workspace, command, *options):
    return journey.run_cli([*command.split()[1:], *options], cwd=workspace)


def _migrate(journey, workspace, path, *options):
    command = MIGRATE.format(path.name)
    return _run(journey, workspace, command, "--format", "json", *options)


def _validate(journey, workspace, path):
    before = journey.snapshot(workspace)
    envelope = _envelope(_run(journey, workspace, VALIDATE.format(path.name)))
    result = envelope["data"]
    assert result["is_valid"] is True, envelope
    assert len(result["files"]) == 1, envelope
    assert Path(result["files"][0]["file"]).name == path.name, envelope
    assert result["files"][0]["valid"] is True, envelope
    assert result["files"][0]["error_count"] == 0, envelope
    # A file on an archived schema is migrated in memory before the checks.
    assert result["verdict"] == "config_runnable", envelope
    assert result["files"][0]["verdict"] == "config_runnable", envelope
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
    # The session preflight compared the sample and the schema with the checkout.
    assert document["schema_version"] == journey.schema_version
    return source, document


@pytest.mark.parametrize(
    "command,refused",
    [
        ("suews inspect site.yml", False),
        ("suews inspect site.yml", True),
        ("suews convert -i site.yml -o new.yml", True),
        (
            "suews convert -i site.yml -o new.yml --forcing old.txt "
            "--forcing-output new.txt --manifest manifest.json",
            True,
        ),
    ],
    ids=["inspect", "inspect-refused", "convert-refused", "forcing-refused"],
)
def test_json_keeps_a_legacy_choice_once(
    journey, migration_workspace, installed_sample, command, refused
):
    source, document = installed_sample
    document["schema_version"] = "2026.6.dev32"
    document["model"]["physics"]["emissions"] = True
    if refused:
        document["sites"][0]["name"] = 5  # Refused by the model after migration.
    _write(source, document)
    if "--forcing" in command:
        (migration_workspace / "old.txt").write_text(
            "iy id it imin sm\n2012 1 0 5 -999\n", encoding="utf-8"
        )
    before = journey.snapshot(migration_workspace)

    result = _run(journey, migration_workspace, command, "--format", "json")

    assert result.returncode == (1 if refused else 0), result.stdout + result.stderr
    envelope = json.loads(result.stdout)
    assert envelope["status"] == ("error" if refused else "warning")
    choice = "model.physics.emissions: true became {heat: L11}"
    (notice,) = [message for message in envelope["warnings"] if choice in message]
    if "inspect" in command:
        assert "2026.6.dev32" in notice and "converted in memory" in notice
    assert result.stdout.count(choice) == 1
    assert choice not in result.stderr
    if refused:
        assert ".name" in envelope["errors"][0]["message"]
    else:
        assert envelope["data"]["physics"]["emissions"]["selected"] == "L11"
    assert journey.snapshot(migration_workspace) == before


def test_inspect_older_sample_without_a_choice_keeps_success(
    journey, migration_workspace, installed_sample
):
    source, document = installed_sample
    document["schema_version"] = "2026.6.dev32"
    _write(source, document)
    result = _run(journey, migration_workspace, "suews inspect site.yml --format json")
    assert _envelope(result)["status"] == "success"


def test_validation_explains_skipped_checks_separately(
    journey, migration_workspace, installed_sample
):
    source, document = installed_sample
    document["schema_version"] = "2026.6.dev33"
    document["model"]["physics"]["emissions"] = True
    document["model"]["control"] = []
    _write(source, document)

    result = _run(
        journey, migration_workspace, VALIDATE.format(source.name),
        "--mode", "public", "--forcing", "off", "--science-fixes", "suggest",
    )

    assert result.returncode == 1, result.stdout + result.stderr
    envelope = json.loads(result.stdout)
    assert envelope["status"] == "error"
    flag, stopped = sorted(envelope["errors"], key=lambda error: error["rule_id"])
    assert flag["issue_code"] == "scheme.unknown_name"
    assert flag["yaml_path"] == "model.physics.emissions"
    assert "true" in flag["message"] and "not run" not in flag["message"]
    assert stopped["issue_code"] == "document.normalisation_failed"
    assert "not run" in stopped["message"]
    assert "model.control must be a mapping" in stopped["message"]
    assert "convert" not in flag["message"] + stopped["message"]


@pytest.fixture
def normalised_current(journey, migration_workspace, installed_sample):
    """Obtain a true no-op input through the first public, same-schema migration.

    The packaged sample still supplies four integral day-of-year values as
    floats. A current schema tag alone therefore does not imply a no-op.
    """
    source, document = installed_sample
    output = source.with_suffix(".migrated.yml")
    before = journey.snapshot(migration_workspace)
    envelope = _envelope(_migrate(journey, migration_workspace, source))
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
        options = [] if target is None else ["--target-version", target]

        preview = _envelope(
            _migrate(journey, migration_workspace, source, *options, "--dry-run")
        )
        assert preview["data"]["results"][0]["status"] == "would_migrate", preview
        assert journey.snapshot(migration_workspace) == before

        migrated = _envelope(_migrate(journey, migration_workspace, source, *options))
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
        _validate(journey, migration_workspace, output)
        if target is not None:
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

        result = _run(journey, migration_workspace, CONVERT)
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

        refused = _migrate(journey, migration_workspace, source)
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
            envelope = _envelope(_migrate(journey, migration_workspace, source))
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
        target = ["--target-version", DEV12]
        first = _envelope(_migrate(journey, migration_workspace, source, *target))
        assert first["data"]["results"][0]["status"] in {"success", "needs_review"}, (
            first
        )
        archived = migration_workspace / "site.migrated.yml"
        assert _read(archived)["schema_version"] == DEV12
        before = journey.snapshot(migration_workspace)
        _validate(journey, migration_workspace, archived)
        same = _envelope(_migrate(journey, migration_workspace, archived, *target))
        assert same["data"]["results"][0]["status"] == "skipped", same
        assert journey.snapshot(migration_workspace) == before
        upgraded = _envelope(_migrate(journey, migration_workspace, archived))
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

    envelope = _envelope(_migrate(journey, migration_workspace, source))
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
        missing = _run(journey, migration_workspace, VALIDATE.format(output.name))
        assert missing.returncode != 0, missing.stdout + missing.stderr
        assert output.name in missing.stdout + missing.stderr
    assert journey.snapshot(migration_workspace) == before
