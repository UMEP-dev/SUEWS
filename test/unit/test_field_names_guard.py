"""Keep the older names of a field in one table, and settle two names in one document.

``core/field_names.py`` lists every name that a field has had. Readers ask it for the
older ones, so no other source file needs to hold them. Where a document gives one
field under two names, the loaders and the converter refuse it. The validator reads
the newest name, reports the other one and leaves both in the file it publishes.

The last sections are about other documents that are refused: a part of the wrong
shape, a loaded model whose label was changed, a key that is written twice.
"""

import ast
from copy import deepcopy
import json
from pathlib import Path
import re
from types import SimpleNamespace

from edited_sample import sample_with
import pytest
import yaml

from supy.data_model.configuration import (
    CURRENT_SCHEMA_VERSION,
    update_yaml_schema_version,
    validate_config_against_schema,
)
from supy.data_model.core import (
    config as cfg_mod,
    field_names as fn,
    physics_families as pf,
)
from supy.data_model.core.config import SUEWSConfig
from supy.data_model.core.df_column_renames import ANOHM_COLUMNS
from supy.data_model.core.type import resolve_rsl_code
from supy.data_model.validation import engine, validate_config
from supy.data_model.validation.core.yaml_helpers import get_value_safe
from supy.data_model.validation.readiness import assess_simulation_readiness
from supy.data_model.validation.rules.typed_view import PhysicsView
from supy.suews_checkpoint import CURRENT_CHECKPOINT_SCHEMA_VERSION, SUEWSCheckpoint
from supy.util.converter.yaml_upgrade import (
    DuplicateKeyError,
    YamlSpellingClashError,
    YamlUpgradeError,
    migrate_document,
    to_current_schema,
    upgrade_yaml,
)

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-MIGRATE", "C-VALID"),
]

REPO = Path(__file__).resolve().parents[2]
NOW = CURRENT_SCHEMA_VERSION


# -- Older names in the source -----------------------------------------------

#: Older names that are ordinary words too, so that finding one says nothing.
WORDS = frozenset({
    "Occupants",
    "cp",
    "depth",
    "leaf_area_index",
    "occupants",
    "path",
    "snow",
    "wwr",
})
CATALOGUE = "src/supy/data_model/validation/catalogue"
CONVERTER = "src/supy/util/converter"
#: The older names that a file holds on purpose, and no others.
KEEPS = {
    # "rcmethod" is the id of a rule, and reports carry it.
    f"{CATALOGUE}/__init__.py": {"rcmethod"},
    f"{CATALOGUE}/rules_core.py": {"rcmethod"},
    f"{CATALOGUE}/stebbs_rules.py": {"rcmethod", "stebbs_method"},
    "docs/generate_rulebook_rst.py": {"rcmethod"},
    # The arguments of a function that takes option codes, and the rule above.
    f"{CATALOGUE}/physics_rules.py": {
        "emissionsmethod",
        "netradiationmethod",
        "ohmincqf",
        "rcmethod",
        "rslmethod",
        "stabilitymethod",
        "stebbs_method",
        "stebbsmethod",
        "storageheatmethod",
    },
    # Names inside the program that are spelt like an older field.
    f"{CATALOGUE}/emissions_rules.py": {"emissions_method"},
    f"{CATALOGUE}/spartacus_ehc_rules.py": {"building_height", "stebbs_method"},
    "src/supy/cmd/table_converter.py": {"output_file"},
    "src/supy/data_model/core/config.py": {
        "building_height",
        "emissions_method",
        "stebbs_method",
    },
    "src/supy/data_model/validation/rules/typed_view.py": {"stebbs_method"},
    # Columns of the run table (df_state).
    "docs/source/tutorials/tutorial_01_quick_start.py": {"dectreeh", "evetreeh"},
    "docs/source/tutorials/tutorial_06_external_coupling.py": {
        "emissionsmethod",
        "snowuse",
    },
    "src/supy/data_model/doc_utils.py": {"sathydraulicconduct"},
    # Conversion steps, which change the name that one release wrote.
    f"{CONVERTER}/table/table.py": {"faimethod"},
    f"{CONVERTER}/yaml_upgrade.py": {
        "Roofx1",
        "Wallx1",
        "outer_cap_fraction",
        "output_file",
    },
    # Text for readers who still search for the older name.
    "docs/generate_temporal_profiles_rst.py": {
        "appliance_profile",
        "metabolism_profile",
        "profile_hot_water_flow",
        "profile_temperature_air_cooling_setpoint",
        "profile_temperature_air_heating_setpoint",
    },
    "mcp/src/suews_mcp/tools/schema_search.py": {"maxconductance"},
    "src/supy/cmd/SUEWS.py": {"output_file"},
    "src/supy/data_model/core/model.py": {"output_file"},
}


def _names(path):
    """The names of arguments and attributes in a Python file, and those in its text."""
    for node in ast.walk(ast.parse(path.read_text(encoding="utf-8"))):
        if isinstance(node, ast.keyword):
            yield node.arg
        elif isinstance(node, ast.Attribute):
            yield node.attr
        elif isinstance(node, ast.Constant) and isinstance(node.value, str):
            yield from re.split(r"[.\[\]]", node.value)


def test_no_other_file_holds_an_older_name():
    columns = {old for old, new in fn.bridge_renames(None).items() if old != new}
    older = {*fn.renames_for(None), *columns, *ANOHM_COLUMNS.values()}
    older = (older | {name.lower() for name in older}) - WORDS
    found = {
        path.relative_to(REPO).as_posix(): names
        for root in ("src/supy", "docs", "mcp/src")
        for path in (REPO / root).rglob("*.py")
        if (names := older.intersection(_names(path)))
    }
    assert found == KEEPS, (
        "Ask supy.data_model.core.field_names for an older name. KEEPS lists exactly the"
        " ones that a file holds, so one that has gone leaves the list."
    )


# -- What readers are told about older names ---------------------------------

SAME = {
    name: name
    for name in (
        "same_albedo_roof",
        "same_albedo_wall",
        "same_emissivity_roof",
        "same_emissivity_wall",
    )
}


def test_a_field_that_moved_into_a_block_is_known_by_its_older_names():
    """The STEBBS options were flat switches before they moved into ``stebbs``."""
    assert fn.fold_targets("ModelControl") == {"forcing_file": ("forcing", "file")}
    names = fn.spellings_of("ModelControl", "forcing.file")
    assert names == ("forcing.file", "forcing_file")
    assert fn.folded_leaves("ModelPhysics", "stebbs", own_only=True) == SAME | {
        "capacitance": "capacitance",
        "outer_cap_fraction": "capacitance",
        "rc_method": "capacitance",
        "rcmethod": "capacitance",
        "setpoint": "setpoint",
        "setpointmethod": "setpoint",
    }
    assert fn.folded_bridge_columns("ModelPhysics", "stebbs") == SAME | {
        "capacitance": "rcmethod",
        "setpoint": "setpointmethod",
    }
    # The forcing file was never a column of the former table.
    assert fn.folded_bridge_columns("ModelControl", "forcing") == {}


def test_the_names_of_one_release_and_the_last_older_name():
    assert fn.names_in("ModelPhysics", "2026.5") == {
        "soil_moisture": "soil_moisture_deficit"
    }
    last = fn.latest_legacy_names("ModelPhysics")
    assert last["roughness_sublayer"] == "rsl_method"
    assert last["capacitance"] == "outer_cap_fraction"
    assert last["stebbs"] == "stebbs_method"
    # `snow` and `leaf_area_index` are today's names; the program uses the older ones.
    assert fn.public_aliases("ModelPhysics", own_only=True) == {
        "leaf_area_index": "laimethod",
        "snow": "snow_use",
    }
    assert fn.public_aliases("StebbsPhysics", own_only=True) == {}
    # Only a reader of old files is told of a name that a retired field had before.
    assert fn.spellings_of("StebbsPhysics", "parameters") == ("parameters",)
    assert fn.spellings_of("StebbsPhysics", "parameters", include_retired=True) == (
        "parameters",
        "parameter_source",
    )
    # Without a class the names of all classes count.
    assert "storedrainprm" in fn.spellings_of(None, "storage_drain_params")


def test_a_name_with_another_meaning_today_is_not_offered_as_an_older_one():
    """``depth`` was in mm and ``layer_depth`` is in m: a new name is not enough."""
    offered = fn.unguarded_renames(None)
    assert (offered["path"], offered["cp"]) == ("dir", "rho_cp")
    assert not {"depth", "output_file"} & offered.keys()


@pytest.mark.parametrize(
    ("field", "newer", "older"),
    [
        ("roughness_sublayer", "rsl_method", "diagmethod"),
        ("roughness_sublayer", "rslmethod", "diagmethod"),
        ("roughness_sublayer_level", "rsl_level", "localclimatemethod"),
    ],
)
def test_readers_of_raw_options_take_the_newest_name(field, newer, older):
    for raw in ({newer: 2, older: 1}, {older: 1, newer: 2}):
        assert pf.read_physics_key(raw, field) == 2
        assert pf.read_renamed_key(raw, field) == 2
        assert PhysicsView(raw).read(field) == 2
        assert get_value_safe(raw, field) == 2
        if field == "roughness_sublayer":
            assert resolve_rsl_code(raw) == 2


@pytest.mark.parametrize(
    ("newer", "older"),
    [
        ("soil_moisture_deficit", "smdmethod"),
        ("smdmethod", "smd_method"),
    ],
)
def test_the_newest_soil_switch_says_whether_soil_moisture_is_observed(newer, older):
    for physics in ({newer: 1, older: 0}, {older: 0, newer: 1}):
        context = SUEWSConfig._resolve_scheme_context_kwargs({
            "model": {"physics": physics}
        })
        assert context["soil_observed"] is True


# -- Two names for one field -------------------------------------------------

#: By case: the label, the part under ``model``, the names that lose by the name
#: that counts, and what the validator reads.
CLASHES = {
    "two older names": (
        "2026.6.dev24",
        {"physics": {"netradiationmethod": 2, "net_radiation_method": 3}},
        {"physics.net_radiation_method": {"physics.netradiationmethod"}},
        {"physics": {"net_radiation_method": 3}},
    ),
    "three names, two older": (
        NOW,
        {"physics": {"snow": 0, "snow_use": 1, "snowuse": 1}},
        {"physics.snow": {"physics.snow_use", "physics.snowuse"}},
        {"physics": {"snow": 0}},
    ),
    "a block under two names": (
        NOW,
        {"control": {"output_file": {"path": "a"}, "output": {"dir": "b"}}},
        {"control.output": {"control.output_file"}},
        {"control": {"output": {"dir": "b"}}},
    ),
    "a block that holds a field twice": (
        NOW,
        {"control": {"output_file": {"path": "a", "dir": "b"}}},
        {"control.output_file.dir": {"control.output_file.path"}},
        {"control": {"output_file": {"dir": "b"}}},
    ),
    "both": (
        "2026.6.dev24",
        {"control": {"output_file": {"path": "a", "dir": "b"}, "output": {}}},
        {
            "control.output_file.dir": {"control.output_file.path"},
            "control.output": {"control.output_file"},
        },
        {"control": {"output": {}}},
    ),
    "an older name for another field": (
        NOW,
        {"control": {"output_file": "a", "output": {"dir": "b"}}},
        {},
        {"control": {"output_file": "a", "output": {"dir": "b"}}},
    ),
    "a field that moved into a block": (
        "2026.6.5",
        {"control": {"forcing_file": "a", "forcing": {"file": "b"}}},
        {"control.forcing.file": {"control.forcing_file"}},
        {"control": {"forcing": {"file": "b"}}},
    ),
    "a field that was renamed and then moved": (
        "2026.6.dev24",
        {"physics": {"rcmethod": 0, "stebbs": {"capacitance": 1}}},
        {"physics.stebbs.capacitance": {"physics.rcmethod"}},
        {"physics": {"stebbs": {"capacitance": 1}}},
    ),
    "two older names beside the block": (
        "2026.6.5",
        {
            "physics": {
                "stebbs": {"enabled": True},
                "rcmethod": 0,
                "outer_cap_fraction": 1,
            }
        },
        {"physics.outer_cap_fraction": {"physics.rcmethod"}},
        {"physics": {"stebbs": {"enabled": True, "capacitance": 1}}},
    ),
    "a field with two older names in a block": (
        "2026.6.dev27",
        {"physics": {"stebbs": {"parameters": 1, "parameter_source": 2}}},
        {"physics.stebbs.parameter_source": {"physics.stebbs.parameters"}},
        {"physics": {"stebbs": {"parameter_source": 2}}},
    ),
    "two switches that became a block": (
        "2026.6.dev24",
        {"physics": {"stebbs_method": 2, "stebbsmethod": 0}},
        {"physics.stebbs_method": {"physics.stebbsmethod"}},
        {"physics": {"stebbs_method": 2}},
    ),
    "a code, before the switch became a block": (
        "2026.4",
        {"physics": {"stebbs": 0, "stebbs_method": 1}},
        {"physics.stebbs": {"physics.stebbs_method"}},
        {"physics": {"stebbs": 0}},
    ),
    "the block and its switch": (
        "2026.5",
        {"physics": {"stebbs": {"enabled": False}, "stebbs_method": 1}},
        {"physics.stebbs.enabled": {"physics.stebbs_method"}},
        {"physics": {"stebbs": {"enabled": False}}},
    ),
    "the block without its switch": (
        "2026.5",
        {"physics": {"stebbs": {"capacitance": 1}, "stebbs_method": 1}},
        {"physics.stebbs": {"physics.stebbs_method"}},
        {"physics": {"stebbs": {"capacitance": 1}}},
    ),
    "an option at three places": (
        "2026.5",
        {
            "physics": {
                "storage_heat": {"ohm": {"include_qf": False}},
                "storage_heat_method": {"scheme": 1, "ohm_inc_qf": True},
                "ohm_inc_qf": 0,
            }
        },
        {
            "physics.storage_heat.ohm.include_qf": {
                "physics.storage_heat_method.ohm_inc_qf",
                "physics.ohm_inc_qf",
            },
            "physics.storage_heat": {"physics.storage_heat_method"},
        },
        {"physics": {"storage_heat": {"ohm": {"include_qf": False}}}},
    ),
    "an option that moves into an empty block": (
        NOW,
        {
            "physics": {
                "storage_heat": {"ohm": {}},
                "storage_heat_method": {"ohm": {"include_qf": False}},
            }
        },
        {"physics.storage_heat": {"physics.storage_heat_method"}},
        {"physics": {"storage_heat": {"ohm": {"include_qf": False}}}},
    ),
    "an option that only the older block gives": (
        NOW,
        {
            "physics": {
                "storage_heat": {"scheme": "ohm"},
                "storage_heat_method": {"ohm": {"include_qf": False}},
                "ohm_inc_qf": True,
            }
        },
        {
            "physics.storage_heat_method.ohm.include_qf": {"physics.ohm_inc_qf"},
            "physics.storage_heat": {"physics.storage_heat_method"},
        },
        {"physics": {"storage_heat": {"value": "ohm"}, "ohm_inc_qf": "exclude"}},
    ),
    "the same, beside a code inside the block": (
        "2026.6.dev32",
        {
            "physics": {
                "storage_heat": {"ohm": {"value": 1}},
                "storage_heat_method": {"ohm": {"include_qf": False}},
            }
        },
        {"physics.storage_heat": {"physics.storage_heat_method"}},
        {"physics": {"storage_heat": {"ohm": {"value": 1}}, "ohm_inc_qf": "exclude"}},
    ),
    "an older option in the older block, beside a code": (
        "2026.6.5",
        {
            "physics": {
                "storage_heat": 1,
                "storage_heat_method": {"ohm": {"ohmincqf": 0}},
            }
        },
        {"physics.storage_heat": {"physics.storage_heat_method"}},
        {"physics": {"storage_heat": 1, "ohm_inc_qf": 0}},
    ),
}


def _reversed(node):
    """The same mappings with their keys in the opposite order."""
    if not isinstance(node, dict):
        return node
    return {key: _reversed(node[key]) for key in reversed(node)}


def _enter(document):
    """Start a validation of *document*: settle its names and convert it."""
    return engine._prepare_validation_entry(document, document, None, first_phase="A")


@pytest.mark.parametrize(
    ("label", "model", "losers", "read"), CLASHES.values(), ids=CLASHES
)
def test_the_newest_name_counts(label, model, losers, read):
    for written in (model, _reversed(model)):
        document = {"schema_version": label, "model": written}
        before = deepcopy(document)
        entry = _enter(document)
        # A list, so that a clash which is found twice is seen.
        assert sorted((c.keep, sorted(c.removals)) for c in entry.clashes) == sorted(
            (f"model.{winner}", sorted(f"model.{name}" for name in names))
            for winner, names in losers.items()
        )
        assert entry.ranked == {"schema_version": label, "model": read}
        # The rules read what a file with only the newest names converts to.
        assert entry.document == to_current_schema(entry.ranked).document
        # The converter leaves the choice to the author of the file.
        if losers:
            with pytest.raises(YamlSpellingClashError):
                to_current_schema(document)
        assert document == before


@pytest.mark.parametrize(
    ("control", "converted", "note"),
    [
        (
            {"output_file": {"path": "a", "format": "txt"}},
            {"output": {"dir": "a", "format": "txt"}},
            "moved model.control.output_file -> model.control.output",
        ),
        (
            {"output_file": "a.txt", "output": {"dir": "b"}},
            {"output": {"dir": "b"}},
            "dropped model.control.output_file: model.control.output is also given",
        ),
        ({"output_file": "a.txt"}, {}, "dropped model.control.output_file string"),
    ],
)
def test_the_older_output_option_is_moved_or_dropped_with_a_note(
    control, converted, note
):
    """It was a block, or the name of a file that was never written."""
    document = {"schema_version": "2026.6.dev24", "model": {"control": control}}
    current = to_current_schema(document)
    assert current.document["model"]["control"] == converted
    [told] = current.advisories
    assert note in told


def test_the_newest_name_counts_in_a_site():
    paved = {"soil_store_capacity": 1, "soilstorecap": 2}
    cover = {"land_cover": {"paved": paved}}
    entry = _enter({"schema_version": NOW, "sites": [{"properties": cover}]})
    [clash] = entry.clashes
    place = "sites[0].properties.land_cover.paved"
    assert clash.keep == f"{place}.soil_store_capacity"
    assert clash.removals == (f"{place}.soilstorecap",)
    [site] = entry.ranked["sites"]
    assert site["properties"]["land_cover"]["paved"] == {"soil_store_capacity": 1}


# -- What a clash does to a validation ---------------------------------------

SNOW_TWICE = {"model.physics.snow": "disabled", "model.physics.snow_use": "enabled"}


def _write(tmp_path, document):
    path = tmp_path / "input.yml"
    path.write_text(yaml.safe_dump(document, sort_keys=False), encoding="utf-8")
    return path


def _publish(source, **options):
    """Validate the file *source*: return the report and the file that is written."""
    report = validate_config(source, forcing="off", write_outputs=True, **options)
    updated = source.with_name(f"updated_{source.name}")
    return report, updated.read_text(encoding="utf-8")


def _found(report):
    return [(issue.rule_id, issue.code, issue.yaml_path) for issue in report.errors]


CLASH = ("spelling_clash", "field.spelling_clash", "model.physics.snow_use")


def test_a_clash_is_reported_and_the_file_stays_as_it_is(tmp_path):
    """Nothing is renamed or repaired while the author still has to choose a name."""
    offers = validate_config(sample_with({}), forcing="off").issues
    assert "SUGGESTION" in {issue.severity for issue in offers}
    document = sample_with(SNOW_TWICE)
    source = _write(tmp_path, document)
    report, published = _publish(source, science_fixes="apply")
    assert CLASH in _found(report)
    [clash] = [issue for issue in report.errors if issue.rule_id == "spelling_clash"]
    assert "'snow'" in clash.message
    assert not any(issue.applied_fix for issue in report.issues)
    assert yaml.safe_load(published) == document


def test_a_short_list_is_filled_up_and_nothing_else_changes(tmp_path):
    height = "sites[0].properties.vertical_layers.height"
    edits = SNOW_TWICE | {
        "model.physics.storage_heat": "ehc",
        f"{height}.value": [0, 9],
    }
    source = _write(tmp_path, sample_with(edits))
    written, noted = source.read_text(encoding="utf-8"), "tstep: 300  # five minutes"
    source.write_text(written.replace("tstep: 300", noted), encoding="utf-8")
    report, published = _publish(source)
    short = "vertical_layer_dimensions", "vertical_layers.dimension_mismatch", height
    assert {CLASH, short} <= {*_found(report)}
    assert noted in published
    filled = edits | {f"{height}.value": [0, 9, None, None]}
    assert yaml.safe_load(published) == sample_with(filled)


@pytest.mark.parametrize("mode", ["public", "dev"])
def test_the_name_that_counts_decides_the_other_findings(mode):
    """Snow is experimental: refused in public mode, noted in development mode."""
    severity = {"public": "ERROR", "dev": "WARNING"}[mode]
    for snow, snow_use, noted in (
        ("enabled", "disabled", [severity]),
        ("disabled", "enabled", []),
    ):
        document = sample_with({
            "model.physics.snow": snow,
            "model.physics.snow_use": snow_use,
        })
        report = validate_config(document, mode=mode)
        assert CLASH in _found(report)
        assert [
            issue.severity
            for issue in report.issues
            if issue.code == "scheme.experimental"
        ] == noted


def test_an_older_file_is_published_with_the_names_of_today(tmp_path):
    release = REPO / "test/fixtures/release_configs/2026.6.5.yml"
    document = yaml.safe_load(release.read_text(encoding="utf-8"))
    document["schema_version"] = "2026.6.5"
    document["model"]["control"] |= {
        "forcing_file": "old.txt",
        "forcing": {"file": "new.txt"},
    }
    report, published = _publish(_write(tmp_path, document))
    assert _found(report) == [
        ("spelling_clash", "field.spelling_clash", "model.control.forcing_file")
    ]
    assert [issue.rule_id for issue in report.issues].count("schema_converted") == 1
    published = yaml.safe_load(published)
    assert published["schema_version"] == NOW
    assert published["model"]["control"]["forcing"]["file"] == "new.txt"
    assert "forcing_file" not in published["model"]["control"]


def test_an_option_that_moved_is_reported_where_it_was_written():
    """The option counts although its block, under the older name, does not."""
    document = sample_with({
        "model.physics.storage_heat": "ohm",
        "model.physics.storage_heat_method": {"ohm": {"include_qf": True}},
    })
    report = validate_config(document)
    assert _found(report) == [
        (
            "spelling_clash",
            "field.spelling_clash",
            "model.physics.storage_heat_method",
        ),
    ]
    assert [
        (issue.severity, issue.yaml_path)
        for issue in report.issues
        if issue.code == "scheme.coefficients_mismatch"
    ] == [("WARNING", "model.physics.storage_heat_method.ohm.include_qf")]


#: By case: the label, the part under ``model.physics``, and where the wrong value is.
WRONG = {
    "in the block that does not count": (
        NOW,
        {
            "storage_heat": "ohm",
            "storage_heat_method": {"ohm": {"include_qf": "wrong"}},
        },
        "storage_heat_method.ohm.include_qf",
    ),
    "under an older name in that block": (
        "2026.6.5",
        {"storage_heat": 1, "storage_heat_method": {"ohm": {"ohmincqf": "wrong"}}},
        "storage_heat_method.ohm.ohmincqf",
    ),
    "in the block that counts": (
        "2026.6.5",
        {"storageheatmethod": {"scheme": 1, "ohmincqf": "wrong"}, "ohm_inc_qf": 0},
        "storageheatmethod.ohmincqf",
    ),
    "in a field that moved into a block": (
        NOW,
        {
            "capacitance": "wrong",
            "outer_cap_fraction": 0,
            "stebbs": {"enabled": True},
        },
        "capacitance",
    ),
}


@pytest.mark.parametrize(("label", "physics", "place"), WRONG.values(), ids=WRONG)
def test_a_wrong_value_is_reported_once_where_it_was_written(label, physics, place):
    document = {"schema_version": label, "model": {"physics": physics}}
    report = validate_config(document, mode="dev")
    assert "spelling_clash" in {issue.rule_id for issue in report.errors}
    assert [found for found in _found(report) if found[1] == "scheme.unknown_name"] == [
        ("invalid_field_value", "scheme.unknown_name", f"model.physics.{place}")
    ]


def test_a_rule_that_waits_for_a_wrong_value_names_its_place():
    _, physics, place = WRONG["in a field that moved into a block"]
    report = validate_config({"model": {"physics": physics}}, mode="dev")
    waits = {
        path for row in report.rule_evaluations for path in row.get("blocked_by", ())
    }
    assert f"model.physics.{place}" in waits
    assert "model.physics.stebbs.capacitance" not in waits


def test_a_run_that_stops_at_an_error_keeps_what_was_found_before():
    _, physics, _ = WRONG["in the block that does not count"]
    document = {"model": {"physics": physics | {"snow": "enabled"}}}
    report = validate_config(document, continue_on_error=False)
    assert [issue.rule_id for issue in report.errors] == [
        "spelling_clash",
        "invalid_field_value",
        "experimental_features",
    ]


def test_a_clash_alone_stops_such_a_run():
    document = sample_with(SNOW_TWICE)
    for keep_going, stages in ((True, "ABC"), (False, "A")):
        report = validate_config(document, continue_on_error=keep_going)
        assert "".join(stage.phase for stage in report.phases) == stages


def test_a_checkpoint_is_compared_although_the_file_is_refused(tmp_path):
    source = _write(tmp_path, sample_with({**SNOW_TWICE, "model.control.tstep": "x"}))
    for grid, wrong in ((1, False), (999, True)):
        checkpoint = SUEWSCheckpoint(
            checkpoint_schema_version=CURRENT_CHECKPOINT_SCHEMA_VERSION,
            last_timestamp="2012-01-01T00:30:00",
            grid_states={grid: json.dumps({"state": {"members": {}}})},
        )
        report = validate_config(source, forcing="off", checkpoint=checkpoint)
        assert CLASH in _found(report)
        codes = {issue.code for issue in report.issues}
        assert ("runtime.restart_grid_mismatch" in codes) == wrong


def test_a_clash_is_listed_beside_a_document_that_cannot_be_converted(tmp_path):
    unreadable = sample_with({**SNOW_TWICE, "schema_version": "unreadable"})
    misshapen = {
        "schema_version": "2026.6.dev17",
        "model": {"control": "x", "physics": {"snow": 0, "snow_use": 1}},
        "sites": [{"properties": []}],
    }
    for document, words in (
        (unreadable, ["unreadable"]),
        (misshapen, ["model.control", "sites[0].properties"]),
    ):
        source = _write(tmp_path, document)
        report, published = _publish(source)
        found = {issue.rule_id: issue for issue in report.errors}
        assert set(found) == {"schema_version", "spelling_clash"}
        assert len(report.errors) == 2
        assert all(word in found["schema_version"].message for word in words)
        assert published == source.read_text(encoding="utf-8")


# -- Documents that a loader or the converter refuses ------------------------


def _refusal(document):
    """Convert *document* and return the error, which leaves the document alone."""
    before = deepcopy(document)
    with pytest.raises(YamlUpgradeError) as refused:
        to_current_schema(document)
    assert document == before
    return refused.value


#: By case: the part under ``model``, how the refusal starts, and the names it gives.
TWICE = {
    "two names for one field": (
        {"physics": {"netradiationmethod": 1, "net_radiation": 2}},
        "More than one spelling of a field at model.physics: ",
        ["netradiationmethod", "net_radiation"],
    ),
    "a field that moved into a block": (
        {"control": {"forcing_file": "a", "forcing": {"file": "b"}}},
        "More than one spelling of a field at model.control: ",
        ["forcing_file", "forcing.file"],
    ),
    "a block under two names": (
        {"control": {"output_file": {"path": "a"}, "output": {"dir": "b"}}},
        "More than one spelling of a field at model.control: ",
        ["model.control.output_file", "model.control.output"],
    ),
    "an option at two places": (
        {"physics": {"storage_heat": {"ohm": {"include_qf": 0}}, "ohm_inc_qf": 1}},
        "model.physics.ohm_inc_qf: ",
        ["storage_heat.ohm.include_qf", "ohm_inc_qf"],
    ),
    "two names in the block of STEBBS": (
        {"physics": {"stebbs": {"capacitance": 1, "rc_method": 1}}},
        "Multiple nested STEBBS physics switches. ",
        ["stebbs.capacitance", "stebbs.rc_method"],
    ),
    "a switch inside and outside that block": (
        {"physics": {"stebbs": {"capacitance": 1}, "capacitance": 1}},
        "Both nested and flat STEBBS physics switches. ",
        ["stebbs.capacitance", "'capacitance'"],
    ),
}


@pytest.mark.parametrize(("model", "start", "names"), TWICE.values(), ids=TWICE)
def test_a_document_that_gives_two_names_is_refused(model, start, names):
    for label in ("2026.6.dev24", NOW):
        said = str(_refusal({"schema_version": label, "model": model}))
        assert said.startswith(start)
        assert all(name in said for name in names)


def test_every_clash_is_named_at_once():
    """A pair of names and a field that moved are found by two different scans."""
    pair, moved = TWICE["two names for one field"], TWICE["an option at two places"]
    physics = pair[0]["physics"] | moved[0]["physics"]
    error = _refusal({"schema_version": "2026.5", "model": {"physics": physics}})
    assert isinstance(error, YamlSpellingClashError)
    assert len(error.clashes) == len(error.fold_clashes) == 1
    assert all(name in str(error) for name in pair[-1] + moved[-1])


def test_a_clash_is_named_beside_an_unclear_soil_moisture_option(tmp_path):
    document = {
        "schema_version": "2026.5",
        "model": {"physics": {"snow": 0, "snow_use": 1, "soil_moisture": 2}},
        "sites": [{"properties": {"soil_observation": {"layer_top": 0}}}],
    }
    for load, source in (
        (SUEWSConfig.from_dict, document),
        (SUEWSConfig.from_yaml, _write(tmp_path, document)),
    ):
        with pytest.raises(ValueError, match="legacy xsmd") as refused:
            load(source)
        assert all(
            name in str(refused.value) for name in ("snow_use", "'snow'", "layer_top")
        )


#: A part of a document that has the wrong shape, and what the refusal says.
MISSHAPEN = [
    ({"model": None}, "model must be a mapping"),
    ({"model": ["x"]}, "model must be a mapping"),
    ({"model": {"control": None}}, "model.control must be a mapping"),
    ({"model": {"control": "x"}}, "model.control must be a mapping"),
    ({"model": {"physics": None}}, "model.physics must be a mapping"),
    ({"model": {"physics": []}}, "model.physics must be a mapping"),
    ({"sites": None}, "sites must be a list of mappings"),
    ({"sites": [None]}, "sites[0] must be a mapping"),
    ({"sites": [1]}, "sites[0] must be a mapping"),
    ({"sites": [{"properties": None}]}, "sites[0].properties must be a mapping"),
    ({"sites": [{"properties": ["x"]}]}, "sites[0].properties must be a mapping"),
    (
        {"sites": [{"properties": {"land_cover": None}}]},
        "sites[0].properties.land_cover must be a mapping",
    ),
    (
        {"sites": [{"properties": {"land_cover": [1]}}]},
        "sites[0].properties.land_cover must be a mapping",
    ),
    (
        {"model": {"control": {"output_file": None}}},
        "model.control.output_file must be a string or a mapping",
    ),
    (
        {"model": {"control": {"output_file": []}}},
        "model.control.output_file must be a string or a mapping",
    ),
    (
        {"model": {"control": {"forcing_file": "a", "forcing": False}}},
        "model.control.forcing",
    ),
]


@pytest.mark.parametrize(("part", "message"), MISSHAPEN)
def test_a_part_of_the_wrong_shape_is_named(part, message):
    """The steps of a conversion read these parts, so they are checked before."""
    for label in ("2026.5", "2026.6.dev24"):
        said = str(_refusal({"schema_version": label, **part}))
        assert message in said
        assert "unexpected structure" not in said


def test_a_step_that_fails_is_named():
    def step(document):
        return document["model"]["control"]["forcing"].get("file")

    document = {"model": {"control": {"forcing": [1]}}}
    with pytest.raises(YamlUpgradeError, match="unexpected structure") as refused:
        migrate_document(document, "2026.6.5", steps=[(("2026.5", NOW), step)])
    assert f"2026.5 -> {NOW} (step)" in str(refused.value)
    assert isinstance(refused.value.__cause__, AttributeError)


# -- The label of a model that is already loaded -----------------------------


@pytest.mark.parametrize("label", ["unreadable", "2026.5", "2099.1", 12, None])
def test_a_model_cannot_change_its_label(label):
    """A loaded model has today's fields, whatever its label is changed to.

    The refusal comes first: the forcing and the checkpoint here are bare objects that
    nothing can read.
    """
    model = SUEWSConfig.from_dict(sample_with({}))
    if label is None:
        del model.schema_version
        word = "missing"
    else:
        model = model.model_copy(update={"schema_version": label})
        word = str(label)
    simulation = SimpleNamespace(
        _config=model, _df_forcing=object(), _checkpoint=object()
    )
    for report in (validate_config(model), assess_simulation_readiness(simulation)):
        [issue] = report.errors
        assert (issue.rule_id, issue.code, issue.yaml_path) == (
            "schema_version",
            "document.schema_unsupported",
            "schema_version",
        )
        assert word in issue.message
    with pytest.raises(ValueError, match=word):
        model.revalidate()


# -- Keys that a YAML file writes twice --------------------------------------


@pytest.mark.parametrize(
    ("text", "path", "marks"),
    [
        (
            "model:\n  control:\n    tstep: 300\n    'tstep': 600\n",
            "model.control.tstep",
            [(2, 4), (3, 4)],
        ),
        ("sites:\n- &a {x: 1, x: 1}\n- *a\n", "sites[0].x", [(1, 6), (1, 12)]),
        ("1: a\n1.0: b\n", "1.0", [(0, 0), (1, 0)]),
        ("model: {<<: {x: 1, x: 2}}", "model.<<.x", [(0, 13), (0, 19)]),
        ("&a tstep: 300\n*a : 600\n", "tstep", [(0, 0), (1, 0)]),
    ],
)
def test_a_key_that_is_written_twice_is_refused(tmp_path, capsys, text, path, marks):
    source, target = tmp_path / "input.yml", tmp_path / "out.yml"
    source.write_text(text, encoding="utf-8")
    with pytest.raises(DuplicateKeyError) as refused:
        SUEWSConfig.from_yaml(source)
    error = refused.value
    assert error.path == path
    assert [(m.line, m.column) for m in (error.first_mark, error.problem_mark)] == marks
    [issue] = validate_config(source).errors
    assert (issue.rule_id, issue.code, issue.yaml_path) == (
        "yaml_parse_error",
        "document.yaml_syntax",
        path,
    )
    assert f"line {marks[1][0] + 1}" in issue.message
    with pytest.raises(YamlUpgradeError):
        upgrade_yaml(source, target)
    schema = tmp_path / "schema.json"
    schema.write_text("{}", encoding="utf-8")
    with pytest.raises(DuplicateKeyError):
        validate_config_against_schema(source, schema)
    assert not update_yaml_schema_version(source, NOW)
    assert f"duplicate key at {path}" in capsys.readouterr().out
    assert source.read_text(encoding="utf-8") == text
    assert not target.exists()


def test_a_merged_key_may_be_written_again():
    """``<<`` fills in what a mapping does not write itself; the first source counts."""
    data = cfg_mod.load_user_yaml(
        "a: &a {k: 1}\nb: &b {k: 2}\nc: {<<: *a, k: 3}\nd: {k: 4, <<: *a}\n"
        "e: {<<: [*a, *b]}\nf: &f {<<: *f}\ng: {'<<': 5}"
    )
    assert [data[name] for name in "cdefg"] == [
        {"k": 3},
        {"k": 4},
        {"k": 1},
        {},
        {"<<": 5},
    ]
