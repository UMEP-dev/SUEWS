"""The field-name ledger and the views computed from it (#2690 PR 1).

``supy.data_model.core.field_names`` records every YAML field rename once, as
a dated event. These tests check the events against each other (the
invariants), against the released sample configurations (each consecutive
pair of release fixtures must agree with the ledger's names) and against
named cases from the schema history.

They make no claim that the views equal the rename tables readers and writers
use today: nothing reads the views yet, so today's readers are the oracle for
that, and the comparison moves to #2690 PR 2, where each reader switches to
the views and its own tests run against them.
"""

from itertools import pairwise
from pathlib import Path
import typing

from pydantic import BaseModel
import pytest
import yaml

from supy import schema_for
from supy.data_model.configuration.version import (
    CURRENT_SCHEMA_VERSION,
    SCHEMA_VERSIONS,
)
from supy.data_model.core.config import SUEWSConfig
import supy.data_model.core.field_names as fn

pytestmark = [pytest.mark.unit, pytest.mark.cfg, pytest.mark.contract("C-MIGRATE")]

_LINEAGE = tuple(SCHEMA_VERSIONS)
_RELEASES = Path(__file__).parents[1] / "fixtures" / "release_configs"


# -- Invariants -----------------------------------------------------------------


def test_every_event_is_dated_by_a_lineage_version_in_order():
    """(i) Every ``at`` is a key of SCHEMA_VERSIONS and the list is in order."""
    positions = [
        _LINEAGE.index(event.at) for event in fn.EVENTS if event.at in _LINEAGE
    ]
    assert [e for e in fn.EVENTS if e.at not in _LINEAGE] == []
    assert positions == sorted(positions)


def test_every_retire_has_a_reason_and_every_fold_a_nested_target():
    assert [e for e in fn.EVENTS if e.kind == "retire" and not e.reason] == []
    assert [e for e in fn.EVENTS if e.kind == "fold" and "." not in e.new] == []


@pytest.mark.parametrize("owner", fn.owners())
def test_no_spelling_names_two_fields(owner):
    """(ii) Replaying an owner's events at every version finds no clash."""
    for version in _LINEAGE:
        # The replay raises LedgerError on a clash, so completing is the check.
        live = set(fn.renames_for(owner, version)) | set(fn.folds_for(owner, version))
        gone = set(fn.retired(owner, version))
        assert not live & gone, (owner, version, sorted(live & gone))
        for spelling in live:
            assert fn.name_at(owner, spelling, version) is not None


def test_owners_merge_without_a_clash():
    """(ii) Across owners, no spelling maps to two names at any version."""
    for version in _LINEAGE:
        fn.renames_for(None, version)


def test_replay_rejects_a_spelling_that_would_name_two_fields():
    events = (
        fn.Event("Demo", "2026.1", "rename", "a", "b"),
        fn.Event("Demo", "2026.4", "rename", "c", "b"),
    )
    with pytest.raises(fn.LedgerError, match="already names another field"):
        fn._replay_events(events, "Demo", "2026.4", folds=True)


def test_replay_rejects_renaming_a_spelling_that_no_longer_names_a_field():
    events = (
        fn.Event("Demo", "2026.1", "rename", "a", "b"),
        fn.Event("Demo", "2026.4", "rename", "a", "c"),
    )
    with pytest.raises(fn.LedgerError, match="no longer names a field"):
        fn._replay_events(events, "Demo", "2026.4", folds=True)


@pytest.mark.parametrize("owner", fn.owners())
def test_every_chain_terminates(owner):
    """(iii) Each view maps straight to a terminal name at every version."""
    for version in _LINEAGE:
        accepted = fn.renames_for(owner, version)
        assert set(accepted.values()).isdisjoint(accepted)
        nested = fn.folds_for(owner, version)
        assert set(nested.values()).isdisjoint(nested)


# -- Released sample configurations ------------------------------------------

# Keys that leave a node of one release fixture while new keys appear in the
# same node of the next, and that the ledger does not record by design.
# (schema version of the newer fixture, node path) -> (keys, reason)
_NOT_RECORDED = {
    ("2026.5", ".model.control"): (
        {"forcing_file", "output_file"},
        "model.control file keys are out of the ledger's scope",
    ),
    ("2026.5", ".model.physics"): (
        {"ohmincqf"},
        "the sample switched to the nested physics-family form "
        "storage_heat.ohm.include_qf, a value form outside the ledger",
    ),
}


def _model_of(cls, name):
    """The data-model class of field *name* of *cls*, through containers."""
    field = cls.model_fields.get(name)
    pending = [] if field is None else [field.annotation]
    while pending:
        annotation = pending.pop()
        if isinstance(annotation, type) and issubclass(annotation, BaseModel):
            return annotation
        pending.extend(typing.get_args(annotation))
    return None


def _compare(cls, old, new, version, path, found):
    """Walk two fixtures side by side and record where they contradict the ledger.

    ``found`` collects contradictions (a renamed or retired spelling kept in
    the newer fixture) and unmatched nodes (keys gone while new keys appear,
    the signature of a rename the ledger lacks).
    """
    if isinstance(old, list) and isinstance(new, list):
        for index, (a, b) in enumerate(zip(old, new)):
            _compare(cls, a, b, version, f"{path}[{index}]", found)
        return
    if cls is None or not (isinstance(old, dict) and isinstance(new, dict)):
        return
    if cls.__name__.startswith("RefValue"):
        return
    owner = cls.__name__

    def name(spelling):
        return fn.name_at(owner, spelling, version)

    new_names = {name(key): key for key in new}
    gone, matched = set(), set()
    for key, value in old.items():
        target = name(key)
        if target is None:
            if key in new:
                found["contradictions"].append((path, owner, key, "retired"))
            continue
        head = target.split(".")[0]
        if target in new_names:
            matched.add(new_names[target])
            if "." not in target:
                current = fn.name_at(owner, key)
                _compare(
                    _model_of(cls, current),
                    value,
                    new[new_names[target]],
                    version,
                    f"{path}.{target}",
                    found,
                )
        elif head in new:
            matched.add(head)
        elif key in new:
            found["contradictions"].append((path, owner, key, target))
        else:
            gone.add(key)
    if gone and set(new) - matched:
        found["unmatched"][version, path] = gone


def _release_pairs():
    tags = sorted(
        (path.stem for path in _RELEASES.glob("*.yml")),
        key=lambda tag: tuple(int(part) for part in tag.split(".")),
    )
    return [(a, b) for a, b in pairwise(tags) if schema_for(a) != schema_for(b)]


def test_release_pairs_cover_the_released_schemas():
    released = {schema_for(b) for _, b in _release_pairs()}
    assert released == {"2026.1", "2026.4", "2026.5"}


@pytest.mark.parametrize(("older", "newer"), _release_pairs())
def test_release_fixtures_follow_the_ledger(older, newer):
    """Each released sample, read through the ledger, names what the next one has.

    A spelling the ledger renames or retires must not survive into the next
    release's sample, and a node must not lose keys while gaining others
    unless the ledger explains the pair or ``_NOT_RECORDED`` names it.
    """
    version = schema_for(newer)
    docs = [
        yaml.safe_load((_RELEASES / f"{tag}.yml").read_text(encoding="utf-8"))
        for tag in (older, newer)
    ]
    found = {"contradictions": [], "unmatched": {}}
    _compare(SUEWSConfig, docs[0], docs[1], version, "", found)
    assert found["contradictions"] == []
    expected = {
        key: keys for key, (keys, _) in _NOT_RECORDED.items() if key[0] == version
    }
    assert found["unmatched"] == expected


# -- Named behaviours ------------------------------------------------------------


def test_soil_selector_chain():
    for spelling in ("smdmethod", "smd_method", "soil_moisture_deficit"):
        assert fn.name_at("ModelPhysics", spelling, "2026.6.dev5") == (
            "soil_moisture_deficit"
        )
        assert fn.name_at("ModelPhysics", spelling) == "soil_moisture"
    assert fn.name_at("ModelPhysics", "smdmethod", "2026.4") == "smdmethod"
    (event,) = fn.step("2026.6.dev8", "2026.6.dev9", "ModelPhysics")
    assert (event.old, event.new, event.guard) == (
        "soil_moisture_deficit",
        "soil_moisture",
        "soil_observed_contract",
    )


def test_daylight_control_reversal_ends_at_the_later_name():
    owner = "StebbsProperties"
    accepted = fn.renames_for(owner)
    assert accepted["control_daylight"] == "daylight_control"
    assert accepted["DaylightControl"] == "daylight_control"
    assert "daylight_control" not in accepted
    assert fn.rank(owner, "daylight_control") == (fn.SHAPE_FLAT, fn.ROLE_CURRENT)
    assert fn.rank(owner, "control_daylight") == (fn.SHAPE_FLAT, fn.ROLE_LEGACY)
    assert [(e.old, e.new) for e in fn.history(owner, "control_daylight")] == [
        ("DaylightControl", "daylight_control"),
        ("daylight_control", "control_daylight"),
        ("control_daylight", "daylight_control"),
    ]


def test_rank_orders_shape_then_role():
    owner = "ModelPhysics"
    spellings = ("stebbs.capacitance", "snow", "snow_use", "snowuse", "capacitance")
    scores = {s: 10 * fn.rank(owner, s)[0] + fn.rank(owner, s)[1] for s in spellings}
    assert scores == {
        "stebbs.capacitance": 12,
        "snow": 3,
        "snow_use": 2,
        "snowuse": 1,
        "capacitance": 1,
    }
    assert fn.rank(owner, "building_type") == (fn.SHAPE_FLAT, fn.ROLE_UNKNOWN)


def test_fold_and_retire_views():
    assert fn.name_at("ModelPhysics", "rcmethod") == "stebbs.capacitance"
    assert fn.name_at("ModelPhysics", "rcmethod", "2026.4") == "rcmethod"
    assert fn.name_at("ArchetypeProperties", "BuildingType") is None
    assert fn.name_at("ArchetypeProperties", "BuildingType", "2026.4") == (
        "BuildingType"
    )


def test_step_returns_the_recorded_events_in_order():
    """``step`` builds across every interval and composes nothing.

    Composing to the final spelling turned ``BuildingType`` (renamed, then
    retired within 2026.4 -> 2026.5) into a rename with no target.
    """
    for v_from, v_to in pairwise(_LINEAGE):
        fn.step(v_from, v_to)
    whole = fn.step(_LINEAGE[0], CURRENT_SCHEMA_VERSION)
    assert whole == tuple(e for e in fn._ordered() if e.at != _LINEAGE[0])
    events = fn.step("2026.4", "2026.5", "ArchetypeProperties")
    building = [
        (e.kind, e.old, e.new)
        for e in events
        if e.old in {"BuildingType", "building_type"}
    ]
    assert building == [
        ("rename", "BuildingType", "building_type"),
        ("retire", "building_type", None),
    ]


def test_step_keeps_each_hop_of_a_chain():
    """A document holding two spellings of one field meets each hop in turn."""
    hops = [
        (e.old, e.new)
        for e in fn.step("2025.12", CURRENT_SCHEMA_VERSION, "ArchetypeProperties")
        if e.old in {"Wallx1", "WallOuterCapFrac"}
    ]
    assert hops == [
        ("Wallx1", "WallOuterCapFrac"),
        ("WallOuterCapFrac", "wall_outer_heat_capacity_fraction"),
    ]


def test_inherited_owners_accept_their_bases_names():
    """``GrassProperties`` accepts ``soildepth`` through ``SurfaceProperties``."""
    assert fn.renames_for("GrassProperties")["soildepth"] == "soil_depth"
    assert fn.renames_for("DectrProperties")["soildepth"] == "soil_depth"
    assert fn._scope("Demo") == frozenset({"Demo"})


def test_additions_are_not_renames():
    """The dev4 STEBBS controls were added, so upgrading to dev4 renames nothing."""
    events = fn.step("2026.6.dev3", "2026.6.dev4", "StebbsProperties")
    assert {e.kind for e in events} == {"add"}
    assert {e.new for e in events} == {
        "internal_shading",
        "reduction_factor_shading",
        "temperature_threshold_shading",
        "radiation_threshold_shading",
        "destination_waste_heat",
        "fraction_convective_heating",
    }
    assert "InternalShading" not in fn.renames_for("StebbsProperties")
    assert fn.rank("StebbsProperties", "internal_shading") == (
        fn.SHAPE_FLAT,
        fn.ROLE_CURRENT,
    )


def test_an_add_must_introduce_a_new_flat_spelling():
    with pytest.raises(fn.LedgerError, match="no old name"):
        fn.Event("Demo", "2026.1", "add", "a", "b")
    with pytest.raises(fn.LedgerError, match="no old name"):
        fn.Event("Demo", "2026.1", "add", None, "x.y")
    events = (
        fn.Event("Demo", "2026.1", "rename", "a", "b"),
        fn.Event("Demo", "2026.4", "add", None, "a"),
    )
    with pytest.raises(fn.LedgerError, match="already names a field"):
        fn._replay_events(events, "Demo", "2026.4", folds=True)


def test_views_reject_an_unknown_version():
    with pytest.raises(fn.LedgerError, match="unknown schema version"):
        fn.renames_for("ModelPhysics", "2099.1")
    with pytest.raises(fn.LedgerError, match="does not precede"):
        fn.step(CURRENT_SCHEMA_VERSION, "2026.4")


def test_rank_knows_a_spelling_before_its_first_recorded_change():
    """``Wallx1`` is the archetype's name until 2026.1 renames it."""
    owner = "ArchetypeProperties"
    assert fn.rank(owner, "Wallx1", "2025.12") == (fn.SHAPE_FLAT, fn.ROLE_CURRENT)
    assert fn.rank(owner, "Wallx1", "2026.1") == (fn.SHAPE_FLAT, fn.ROLE_LEGACY)
    assert fn.rank("SurfaceProperties", "soildepth", "2026.4") == (
        fn.SHAPE_FLAT,
        fn.ROLE_CURRENT,
    )
    assert fn.rank(owner, "no_such_field", "2025.12") == (
        fn.SHAPE_FLAT,
        fn.ROLE_UNKNOWN,
    )


def test_continuation_and_cross_facet_retirements_are_dated():
    """The retirements of #2003 and #2085, with owner, version and guard."""
    recorded = {
        (e.owner, e.at, e.old, e.guard)
        for e in fn.EVENTS
        if e.kind == "retire" and e.ref in {"#2003", "#2085"}
    }
    dev14 = ("dt_since_start", "tair_av", "tstep_prev", "l_mod", "ustar", "ra_h")
    assert recorded == {
        ("InitialStates", "2026.6.dev13", "qn_surfs", "radiation_memory_placeholder"),
        ("InitialStates", "2026.6.dev13", "dqndt_surf", "radiation_memory_placeholder"),
        *(
            ("InitialStates", "2026.6.dev14", name, "continuation_placeholder")
            for name in (*dev14, "rb", "rs")
        ),
        ("InitialStateVeg", "2026.6.dev14", "wu", "continuation_placeholder"),
        ("RoofLayer", "2026.6.dev22", "wall_specular_frac", None),
        ("WallLayer", "2026.6.dev22", "roof_albedo_dir_mult_fact", None),
    }
    for veg in ("InitialStateEvetr", "InitialStateDectr", "InitialStateGrass"):
        assert fn.name_at(veg, "wu", "2026.6.dev13") == "wu"
        assert fn.name_at(veg, "wu", "2026.6.dev14") is None


def test_building_layers_carry_the_surface_renames():
    """Roofs and walls renamed their copies of three surface fields at 2026.5."""
    for owner in ("RoofLayer", "WallLayer"):
        assert fn.name_at(owner, "wetthresh", "2026.4") == "wetthresh"
        assert fn.name_at(owner, "wetthresh", "2026.5") == "wet_threshold"
