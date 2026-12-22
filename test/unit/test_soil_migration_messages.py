"""Validator and loader guidance for observed soil moisture (current and legacy YAML)."""

from copy import deepcopy
from pathlib import Path
import shutil
import warnings

import pytest
import yaml

from supy._env import trv_supy_module
from supy.data_model.core.config import SUEWSConfig
from supy.data_model.core.model import SMDMethod
from supy.data_model.validation import validate_config
from supy.data_model.validation.pipeline.structure_checks import (
    is_declared_schema_field,
)
from supy.util.converter.yaml_upgrade import to_current_schema

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-ERROR", "C-MIGRATE"),
]
SAMPLE = trv_supy_module / "sample_data" / "sample_config.yml"
FIXTURES = Path(__file__).parents[1] / "fixtures" / "soil_observation"


def _fixture(name, *, labelled=True):
    """Read a fixture; without its label the entry does not convert it first."""
    cfg = yaml.safe_load((FIXTURES / name).read_text(encoding="utf-8"))
    if not labelled:
        del cfg["schema_version"]
    return cfg


def _current_canonical():
    """Return ``canonical.yml`` in the current layout, without a schema label."""
    cfg = to_current_schema(_fixture("canonical.yml")).document
    del cfg["schema_version"]
    return cfg


def _validate(cfg, tmp_path, *, mode="public", forcing="off"):
    """Validate ``cfg`` as ``suews validate`` does; return its findings and updated YAML."""
    source = tmp_path / "user.yml"
    source.write_text(yaml.safe_dump(cfg, sort_keys=False), encoding="utf-8")
    report = validate_config(str(source), mode=mode, forcing=forcing, write_outputs=True)
    updated = tmp_path / "updated_user.yml"
    return report.issues, (
        yaml.safe_load(updated.read_text(encoding="utf-8")) if updated.exists() else None
    )


def _soil_findings(issues):
    """Return the errors and warnings about the soil-moisture selector or sensor block."""
    return [
        issue
        for issue in issues
        if issue.severity in {"ERROR", "WARNING"}
        and any(
            name in f"{issue.yaml_path} {issue.message}"
            for name in ("soil_moisture", "soil_observation", "soil_field_capacity")
        )
    ]


def test_declared_optional_fields_are_schema_fields():
    assert is_declared_schema_field("sites[0].properties.soil_observation")
    assert is_declared_schema_field(
        "sites[0].properties.land_cover.paved.soil_field_capacity"
    )
    assert not is_declared_schema_field("sites[0].properties.not_a_field")
    assert not is_declared_schema_field("sites[0].properties.soil_observation.smcap")


@pytest.mark.parametrize("mode", ["public", "dev"])
def test_current_observed_yaml_is_not_flagged(tmp_path, mode):
    issues, _ = _validate(_current_canonical(), tmp_path, mode=mode)
    assert _soil_findings(issues) == []


def test_legacy_observed_yaml_gets_migration_not_rename(tmp_path):
    issues, updated = _validate(_fixture("legacy_method1.yml", labelled=False), tmp_path)
    findings = [i for i in _soil_findings(issues) if i.rule_id == "schema_completeness"]
    # One finding for the whole legacy contract, none for its separate fields.
    assert [(i.severity, i.code, i.yaml_path) for i in findings] == [
        ("ERROR", "field.legacy_name", "model.physics")
    ]
    assert "Legacy observed soil moisture" in findings[0].message
    assert "--forcing forcing.txt" in findings[0].message
    # The user's selector and sensor block are left as given.
    physics = updated["model"]["physics"]
    assert "soil_moisture_deficit" in physics and "soil_moisture" not in physics
    assert "depth" in updated["sites"][0]["properties"]["soil_observation"]


def test_labelled_legacy_observed_yaml_is_refused_with_the_coordinated_command(tmp_path):
    issues, updated = _validate(_fixture("legacy_method1.yml"), tmp_path)
    assert [(i.severity, i.code, i.yaml_path) for i in issues] == [
        ("ERROR", "document.schema_unsupported", "schema_version")
    ]
    assert "legacy observed soil moisture" in issues[0].message
    assert "--forcing forcing.txt --forcing-output new/forcing.txt" in issues[0].message
    assert updated is None


def test_drift_hint_for_current_schema_does_not_suggest_conversion():
    cfg = yaml.safe_load(SAMPLE.read_text(encoding="utf-8"))
    cfg["sites"][0]["properties"]["land_cover"]["paved"]["not_a_field"] = 1
    with pytest.raises(ValueError) as caught:
        SUEWSConfig.from_dict(cfg)
    message = str(caught.value)
    assert "not_a_field" in message
    assert "already declares the current schema version" in message
    assert "suews-convert" not in message


def test_drift_hint_for_legacy_observed_yaml_gives_coordinated_command():
    cfg = yaml.safe_load((FIXTURES / "legacy_method1.yml").read_text(encoding="utf-8"))
    # The legacy selector name also raises its own deprecation warning.
    with warnings.catch_warnings():
        warnings.simplefilter("ignore", DeprecationWarning)
        with pytest.raises(ValueError) as caught:
            SUEWSConfig.from_dict(deepcopy(cfg))
    message = str(caught.value)
    assert "legacy observed soil moisture" in message
    assert "--forcing forcing.txt --forcing-output new/forcing.txt" in message
    assert "suews-convert -i <old.yml> -o <new.yml>" not in message


def test_modelled_yaml_with_stale_sensor_block_is_a_plain_upgrade(tmp_path):
    # The file names its older schema, so the entry and the load convert it as a
    # plain upgrade (gh#2690): modelled soil moisture, the stale sensor block dropped.
    cfg = _fixture("legacy_method1.yml")
    cfg["model"]["physics"]["soil_moisture_deficit"] = 0
    issues, updated = _validate(cfg, tmp_path)
    assert "document.schema_older" in {i.code for i in issues}
    assert [i for i in _soil_findings(issues) if i.code != "document.schema_older"] == []
    assert "soil_moisture_deficit" not in updated["model"]["physics"]
    with warnings.catch_warnings():
        warnings.simplefilter("ignore", DeprecationWarning)
        loaded = SUEWSConfig.from_dict(cfg)
    assert loaded.model.physics.soil_moisture == SMDMethod.MODELLED
    assert loaded.sites[0].properties.soil_observation is None


@pytest.mark.parametrize(
    "selector,expected",
    [
        (1, True),
        (2, True),
        (1.0, True),
        (2.0, True),
        ({"value": 2.0}, True),
        ("2.0", True),
        ("observed_volumetric", True),
        ("SMDMethod.OBSERVED", True),
        (0, False),
        (0.0, False),
        ({"value": 0.0}, False),
        ("modelled", False),
    ],
)
def test_legacy_selector_values_resolve_numerically(selector, expected):
    from supy.data_model.core.config import _uses_legacy_observed_soil

    cfg = yaml.safe_load((FIXTURES / "legacy_method1.yml").read_text(encoding="utf-8"))
    cfg["model"]["physics"]["soil_moisture_deficit"] = selector
    assert _uses_legacy_observed_soil(cfg) is expected


@pytest.mark.parametrize("alias", ["smdmethod", "soil_moisture_deficit"])
def test_selector_alias_without_a_label_is_reported_not_renamed(tmp_path, alias):
    from supy.data_model.core.config import _uses_legacy_observed_soil

    cfg = _current_canonical()
    physics = cfg["model"]["physics"]
    physics[alias] = physics.pop("soil_moisture")
    assert not _uses_legacy_observed_soil(cfg)
    issues, updated = _validate(cfg, tmp_path)
    # Without a label the file is read as current (gh#2671): the older name is
    # an unknown key and the current one is missing.
    assert {
        (i.code, i.yaml_path) for i in issues if i.severity == "ERROR"
    } == {
        ("field.missing", "model.physics.soil_moisture"),
        ("field.unknown", f"model.physics.{alias}"),
    }
    assert alias in updated["model"]["physics"]


@pytest.mark.parametrize(
    "key,schema_version,expected",
    [
        ("smdmethod", None, True),
        ("smdmethod", "2026.6.dev5", True),
        ("smdmethod", "2026.6.dev8", True),
        ("smdmethod", "2026.6.dev9", False),
        ("smdmethod", "2026.7", False),
        # A declared older schema needs the xsmd conversion whatever the spelling;
        # an undeclared one with the canonical name is taken as current.
        ("soil_moisture", None, False),
        ("soil_moisture", "2026.6.dev5", True),
        ("soil_moisture", "2026.6.dev8", True),
        ("soil_moisture", "2026.6.dev9", False),
    ],
)
def test_selector_without_observation_block_follows_schema_version(
    key, schema_version, expected
):
    from supy.data_model.core.config import _uses_legacy_observed_soil

    cfg = {"model": {"physics": {key: 1}}, "sites": [{"properties": {}}]}
    if schema_version is not None:
        cfg["schema_version"] = schema_version
    assert _uses_legacy_observed_soil(cfg) is expected


def test_misspelt_child_of_unsampled_optional_block_is_reported(tmp_path):
    from supy.data_model.validation.pipeline.structure_checks import find_extra_parameters

    standard = yaml.safe_load(SAMPLE.read_text(encoding="utf-8"))
    cfg = _current_canonical()
    assert find_extra_parameters(deepcopy(cfg), deepcopy(standard)) == []
    cfg["sites"][0]["properties"]["soil_observation"]["bogus"] = 1
    extras = find_extra_parameters(cfg, standard)
    assert extras == ["sites[0].properties.soil_observation.bogus"]
    issues, _ = _validate(cfg, tmp_path)
    assert {(i.code, i.yaml_path) for i in issues if i.severity == "ERROR"} == {
        ("field.unknown", "sites[0].properties.soil_observation.bogus")
    }


def _partially_migrated():
    """legacy_method1.yml with one canonical key added, all else legacy."""
    cfg = yaml.safe_load((FIXTURES / "legacy_method1.yml").read_text(encoding="utf-8"))
    cfg["sites"][0]["properties"]["soil_observation"]["layer_top"] = 0
    return cfg


def _mixed_sites():
    """A legacy site alongside a site that already carries canonical bounds."""
    cfg = yaml.safe_load((FIXTURES / "legacy_method1.yml").read_text(encoding="utf-8"))
    canonical = yaml.safe_load((FIXTURES / "canonical.yml").read_text(encoding="utf-8"))
    second = deepcopy(cfg["sites"][0])
    second["name"], second["gridiv"] = "S2", 2
    second["properties"]["soil_observation"] = deepcopy(
        canonical["sites"][0]["properties"]["soil_observation"]
    )
    cfg["sites"].append(second)
    return cfg


def _method2_with_canonical_bounds():
    cfg = yaml.safe_load((FIXTURES / "canonical.yml").read_text(encoding="utf-8"))
    cfg["model"]["physics"]["soil_moisture"] = 2
    return cfg


MIXED_CASES = {
    "partially_migrated": (
        _partially_migrated,
        ["sites[0].properties.soil_observation: legacy depth, smcap; canonical layer_top"],
    ),
    "mixed_sites": (
        _mixed_sites,
        [
            "sites[0].properties.soil_observation: legacy depth, smcap",
            "sites[1].properties.soil_observation: canonical layer_top, layer_depth",
        ],
    ),
    "method2_with_canonical_bounds": (
        _method2_with_canonical_bounds,
        [
            "model.physics.soil_moisture: legacy method 2 (gravimetric)",
            "sites[0].properties.soil_observation: canonical layer_top, layer_depth",
        ],
    ),
}


@pytest.mark.parametrize("case", sorted(MIXED_CASES))
def test_mixed_soil_contracts_are_legacy_and_named(case):
    from supy.data_model.core.config import (
        _soil_contract_conflicts,
        _uses_legacy_observed_soil,
    )

    build, expected = MIXED_CASES[case]
    cfg = build()
    assert _uses_legacy_observed_soil(cfg)
    assert _soil_contract_conflicts(cfg) == expected


@pytest.mark.parametrize("fixture", ["legacy_method1.yml", "canonical.yml"])
def test_single_soil_contract_is_not_a_conflict(fixture):
    from supy.data_model.core.config import _soil_contract_conflicts

    cfg = yaml.safe_load((FIXTURES / fixture).read_text(encoding="utf-8"))
    assert _soil_contract_conflicts(cfg) == []


@pytest.mark.parametrize("case", sorted(MIXED_CASES))
def test_validation_keeps_and_reports_mixed_soil_contracts(tmp_path, case):
    build, expected = MIXED_CASES[case]
    cfg = build()
    del cfg["schema_version"]
    issues, updated = _validate(cfg, tmp_path)
    [finding] = [i for i in issues if i.code == "field.legacy_name"]
    assert (finding.severity, finding.yaml_path) == ("ERROR", "model.physics")
    assert "Both legacy and canonical soil-moisture inputs were supplied" in finding.message
    for entry in expected:
        assert entry in finding.message
    # The user's selector and both key families are left as given.
    assert updated["model"]["physics"].keys() & {"soil_moisture_deficit", "soil_moisture"} == (
        cfg["model"]["physics"].keys() & {"soil_moisture_deficit", "soil_moisture"}
    )
    for index, site in enumerate(cfg["sites"]):
        given = site["properties"]["soil_observation"]
        kept = updated["sites"][index]["properties"]["soil_observation"]
        assert set(given) <= set(kept)


@pytest.mark.parametrize("case", ["partially_migrated", "mixed_sites"])
def test_drift_hint_for_mixed_soil_contracts_names_the_conflict(case):
    build, expected = MIXED_CASES[case]
    with warnings.catch_warnings():
        warnings.simplefilter("ignore", DeprecationWarning)
        with pytest.raises(ValueError) as caught:
            SUEWSConfig.from_dict(build())
    message = str(caught.value)
    assert "Both legacy and canonical soil-moisture inputs were supplied" in message
    for entry in expected:
        assert entry in message
    assert "suews-convert -i <old.yml> -o <new.yml>" not in message
    assert "this YAML uses legacy observed soil moisture" not in message


def _structure_and_forcing_messages(tmp_path, yaml_name):
    """Validate a fixture with the legacy xsmd forcing file; return the messages of both checks."""
    cfg = _fixture(yaml_name, labelled=False)
    cfg["model"]["control"]["forcing"]["file"]["value"] = "forcing.txt"
    shutil.copy(FIXTURES / "legacy_method1.txt", tmp_path / "forcing.txt")
    with warnings.catch_warnings():
        warnings.simplefilter("ignore", FutureWarning)
        issues, _ = _validate(cfg, tmp_path, forcing="on")
    return "\n".join(
        i.message for i in issues if i.rule_id in {"schema_completeness", "forcing_data"}
    )


def test_structure_and_forcing_checks_share_one_convert_hint(tmp_path):
    """The two checks give the conversion command once between them.

    The model check refuses the same file with a message of its own that
    repeats the command, so the whole report still shows it twice.
    """
    from supy.util._forcing import SOIL_CONVERT_HINT, UNITS_MIGRATION_GUIDE

    messages = _structure_and_forcing_messages(tmp_path, "legacy_method1.yml")
    assert "Legacy observed soil moisture" in messages
    assert "legacy xsmd forcing and the legacy observed soil-moisture methods" in messages
    assert messages.count(SOIL_CONVERT_HINT) == 1
    assert messages.count(UNITS_MIGRATION_GUIDE) == 1


def test_xsmd_forcing_alone_keeps_its_convert_hint(tmp_path):
    from supy.util._forcing import SOIL_CONVERT_HINT

    messages = _structure_and_forcing_messages(tmp_path, "canonical.yml")
    assert "Legacy observed soil moisture" not in messages
    assert messages.count(SOIL_CONVERT_HINT) == 1
