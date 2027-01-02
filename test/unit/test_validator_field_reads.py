"""Each check declares exactly the configuration fields it reads."""

import pytest
from validator_field_reads import (
    WHOLE_FILE_CHECKS,
    configurations,
    hold_back_fields,
    observe,
    schema_blocks,
    schema_fields,
)

from supy.data_model.validation.catalogue.field_paths import field_paths
from supy.data_model.validation.catalogue.rules_core import (
    MAIN_PASS_LEVELS,
    RulesRegistry,
    ValidationContext,
)

pytestmark = [pytest.mark.unit, pytest.mark.cfg, pytest.mark.contract("C-VALID")]

CATALOGUE = RulesRegistry.catalogue()
DECLARED = {
    check: set(meta.reads)
    for check, meta in CATALOGUE.items()
    if meta.reads and check not in WHOLE_FILE_CHECKS
}


def test_whole_file_checks_are_the_only_ones_that_name_no_field():
    assert {
        check
        for check in CATALOGUE
        if set(CATALOGUE[check].reads) == {"model", "sites"}
    } == (WHOLE_FILE_CHECKS)


@pytest.mark.parametrize("check", sorted(DECLARED))
def test_declared_paths_are_schema_fields(check):
    """A path under a renamed or removed field must not stay declared."""
    meta = CATALOGUE[check]
    judged = {*meta.judges_alone, *meta.judges_together, *meta.judges_on_load}
    assert not (DECLARED[check] | judged) - schema_fields() - schema_blocks()


def test_each_check_declares_what_it_reads():
    """One test for all checks, as running them takes long; it names each fault."""
    observed = observe(configurations())
    ran = observed.ran - WHOLE_FILE_CHECKS
    faults = [f"{check} never ran" for check in sorted(DECLARED.keys() - ran)]
    faults += [f"{check} declares nothing" for check in sorted(ran - DECLARED.keys())]
    for check in sorted(DECLARED.keys() & ran):
        declared = DECLARED[check]
        asked = observed.blocks[check]
        uncovered = {
            block
            for block in asked
            if not any(p == block or p.startswith(f"{block}.") for p in declared)
        }
        # A block name must not stand in for the fields read inside it.
        not_asked = (declared & schema_blocks()) - asked
        for fault, paths in (
            ("reads undeclared fields", observed.fields[check] - declared),
            ("asks for undeclared blocks", uncovered),
            ("declares blocks it does not ask for as a whole", not_asked),
        ):
            if paths:
                faults.append(f"{check} {fault}: {sorted(paths)}")
    assert not faults, "\n".join(faults)


def test_a_check_is_held_back_only_by_fields_it_reads():
    """A wrong value elsewhere in a block must not stop a check from running."""
    unrelated = {
        (check, field)
        for data in configurations().values()
        for check, fields in hold_back_fields(data).items()
        for field in fields
        if not any(
            field == path or field.startswith(f"{path}.")
            for path in CATALOGUE[check].reads
        )
    }
    assert not unrelated


def _held_by(data):
    """Return the checks held back on *data* and the keys that hold them."""
    registry = RulesRegistry(
        context=ValidationContext(yaml_data=data, profile="dev"),
        levels=MAIN_PASS_LEVELS,
    )
    _, records = registry.run_validation_with_records(profile="dev")
    return {r.rule_id: r.blocked_by for r in records if r.status == "blocked"}


def test_a_misspelt_key_holds_back_checks_that_would_read_the_default():
    """A check must not judge the schema default in place of a misspelt value."""
    data = configurations()["ehc_spartacus"]
    layers = data["sites"][0]["properties"]["vertical_layers"]
    layers["veg_extx"] = layers.pop("veg_ext")
    held_by = _held_by(data)
    assert held_by["vertical_layer_dimensions"] == (
        "sites[0].properties.vertical_layers.veg_extx",
    )
    # Reads other fields of the same block, none of them misspelt.
    assert "ehc_facet_inputs_present" not in held_by


def test_a_misspelt_key_without_a_default_leaves_the_check_running():
    """The field is then missing, which is for the check to say."""
    data = configurations()["sample"]
    conductance = data["sites"][0]["properties"]["conductance"]
    conductance["g_kx"] = conductance.pop("g_k")
    assert "conductance_parameters_present" not in _held_by(data)


@pytest.mark.parametrize(
    "written",
    [
        pytest.param({"veg_scale": [1.0, 1.0, 1.0], "veg_scalex": 2.0}, id="beside"),
        pytest.param({"vegetation_scale": 2.0}, id="unlike"),
    ],
)
def test_other_unknown_keys_hold_nothing_back(written):
    """The field is in the file, or nothing says that the key stands for it."""
    data = configurations()["ehc_spartacus"]
    layers = data["sites"][0]["properties"]["vertical_layers"]
    del layers["veg_scale"]
    layers |= written
    assert "spartacus_geometry" not in _held_by(data)


def test_a_key_from_an_older_schema_is_not_a_misspelling():
    data = configurations()["sample"]
    surface = data["sites"][0]["properties"]["land_cover"]["evetr"]
    surface["beta_bioco2"] = surface.pop("beta_bio_co2")
    held_by = _held_by(data)
    assert "sites[0].properties.land_cover.evetr.beta_bioco2" not in {
        key for keys in held_by.values() for key in keys
    }


@pytest.mark.parametrize(
    ("option", "written"),
    [
        ("leaf_area_index", {"value": 1, "valuee": 2}),
        ("snow", {"enabledd": True}),
    ],
)
def test_an_unknown_key_under_a_respelt_option_is_no_obstacle(option, written):
    """The model names the option by its current key, the file by another."""
    data = configurations()["sample"]
    data["model"]["physics"][option] = written
    assert "schema_completeness" not in _held_by(data)


def test_patterns_expand_to_single_fields():
    assert field_paths("a.<vegetated>.{x,y}", "a.grass.x", "b.*.c") == (
        "a.evetr.x",
        "a.evetr.y",
        "a.dectr.x",
        "a.dectr.y",
        "a.grass.x",
        "a.grass.y",
        "b.*.c",
    )
    with pytest.raises(KeyError):
        field_paths("a.<vegetation>.x")
