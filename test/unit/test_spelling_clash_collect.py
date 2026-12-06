"""Every spelling clash in a document is found in one pass, as data.

``find_spelling_clashes`` returns one record per option, with paths the
input holds, settled by the rank of each spelling rather than by key order.
For ``model.physics`` the ranking is the one ``ModelPhysics`` raises from,
so the loader and the validator always keep the same spelling.
"""

from __future__ import annotations

import copy
import itertools
import warnings

from pydantic import ValidationError
import pytest

from supy.data_model.core.field_errors import SpellingClash, SpellingClashError
from supy.data_model.core.field_renames import (
    ARCHETYPEPROPERTIES_RENAME_CHAIN,
    MODEL_RENAME_CHAINS,
    RAW_YAML_FIELD_RENAMES,
    SNOWPARAMS_RENAME_CHAIN,
    STEBBSPROPERTIES_RENAME_CHAIN,
    find_spelling_clashes,
    rename_chain_clashes,
    rename_keys_recursive,
)
from supy.data_model.core.model import ModelPhysics
from supy.data_model.core.site import ArchetypeProperties, SnowParams, StebbsProperties

pytestmark = [pytest.mark.unit, pytest.mark.cfg, pytest.mark.contract("C-VALID")]

_PHYSICS = ("model", "physics")


def _physics(**keys):
    return {"model": {"physics": dict(keys)}}


def _at(*steps):
    return (*_PHYSICS, *steps)


# Each case: document, then (option, kept, set aside) for every clash.
_DOCUMENTS = {
    "public alias beside a legacy name": (
        _physics(snow=1, snowuse=0),
        [(_at("snow_use"), _at("snow"), {_at("snowuse")})],
    ),
    "three spellings of one option": (
        _physics(snowuse=0, snow_use=1, snow=1),
        [(_at("snow_use"), _at("snow"), {_at("snowuse"), _at("snow_use")})],
    ),
    "STEBBS block beside two legacy masters": (
        _physics(stebbsmethod=1, stebbs_method=1, stebbs={"enabled": True}),
        [(_at("stebbs"), _at("stebbs"), {_at("stebbsmethod"), _at("stebbs_method")})],
    ),
    "two legacy masters and no current one": (
        _physics(stebbsmethod=1, stebbs_method=1),
        [(_at("stebbs"), None, {_at("stebbsmethod"), _at("stebbs_method")})],
    ),
    "OHMIncQF nested twice and flat": (
        _physics(
            storage_heat={"ohm": {"include_qf": True, "ohm_inc_qf": 1}}, ohm_inc_qf=0
        ),
        [
            (
                _at("ohm_inc_qf"),
                _at("storage_heat", "ohm", "include_qf"),
                {_at("storage_heat", "ohm", "ohm_inc_qf"), _at("ohm_inc_qf")},
            )
        ],
    ),
    "OHMIncQF below a renamed parent": (
        _physics(storageheatmethod={"ohm": {"include_qf": True}}, ohmincqf=1),
        [
            (
                _at("ohm_inc_qf"),
                _at("storageheatmethod", "ohm", "include_qf"),
                {_at("ohmincqf")},
            )
        ],
    ),
    "flat STEBBS switch beside the nested block": (
        _physics(stebbs={"enabled": True}, setpointmethod=1),
        [(_at("stebbs", "setpoint"), None, {_at("setpointmethod")})],
    ),
    "STEBBS public alias beside its internal leaf": (
        _physics(
            stebbs={"enabled": True, "parameter_source": "default", "parameters": 1}
        ),
        [
            (
                _at("stebbs", "parameters"),
                _at("stebbs", "parameter_source"),
                {_at("stebbs", "parameters")},
            )
        ],
    ),
    "constant split fraction nested and flat": (
        _physics(
            kdown_split_method={"constant": {"sw_dn_direct_frac": 0.3}},
            sw_dn_direct_frac=0.5,
        ),
        [
            (
                _at("sw_dn_direct_frac"),
                _at("kdown_split_method", "constant", "sw_dn_direct_frac"),
                {_at("sw_dn_direct_frac")},
            )
        ],
    ),
    "a clash inside a list of sites": (
        {"sites": [{"properties": {"irrfrac": 0.1, "irrigation_fraction": 0.2}}]},
        [
            (
                ("sites", 0, "properties", "irrigation_fraction"),
                ("sites", 0, "properties", "irrigation_fraction"),
                {("sites", 0, "properties", "irrfrac")},
            )
        ],
    ),
    "two options at once": (
        _physics(snow=1, snowuse=0, stebbs={"enabled": True}, setpointmethod=1),
        [
            (_at("snow_use"), _at("snow"), {_at("snowuse")}),
            (_at("stebbs", "setpoint"), None, {_at("setpointmethod")}),
        ],
    ),
    "no clash": (_physics(snow=1, storage_heat={"ohm": {"include_qf": True}}), []),
}


def _as_sets(clashes):
    return sorted(
        ((c.option, c.kept, frozenset(c.set_aside)) for c in clashes), key=repr
    )


def _expected(rows):
    return sorted(((o, k, frozenset(s)) for o, k, s in rows), key=repr)


@pytest.mark.parametrize(
    ("document", "expected"), list(_DOCUMENTS.values()), ids=list(_DOCUMENTS)
)
def test_every_clash_is_found_once_per_option(document, expected) -> None:
    assert _as_sets(find_spelling_clashes(document)) == _expected(expected)


def _reordered(mapping):
    """Every order of the keys of *mapping*."""
    items = list(mapping.items())
    for order in itertools.permutations(items):
        yield dict(order)


_PHYSICS_DOCUMENTS = {
    name: case for name, case in _DOCUMENTS.items() if "model" in case[0]
}


@pytest.mark.parametrize(
    ("document", "expected"),
    list(_PHYSICS_DOCUMENTS.values()),
    ids=list(_PHYSICS_DOCUMENTS),
)
def test_the_result_does_not_depend_on_key_order(document, expected) -> None:
    physics = document["model"]["physics"]
    for physics_order in _reordered(physics):
        reordered = {"model": {"physics": physics_order}}
        assert _as_sets(find_spelling_clashes(reordered)) == _expected(expected)


def _walk(document, path):
    node = document
    for step in path:
        node = node[step]
    return node


@pytest.mark.parametrize(
    ("document", "expected"), list(_DOCUMENTS.values()), ids=list(_DOCUMENTS)
)
def test_every_path_names_a_key_the_document_holds(document, expected) -> None:
    for clash in find_spelling_clashes(document):
        for path in (*clash.set_aside, *([clash.kept] if clash.kept else [])):
            _walk(document, path)  # raises if the path is not in the input


def test_the_document_is_not_changed() -> None:
    document, _ = _DOCUMENTS["three spellings of one option"]
    before = copy.deepcopy(document)
    find_spelling_clashes(document)
    assert document == before


@pytest.mark.parametrize(
    ("physics", "expected_options"),
    [
        pytest.param(
            {
                "storage_heat": {"ohm": {"include_qf": "invalid"}},
                "ohmincqf": 0,
                "stebbs": {"enabled": True, "parameter_source": "d", "parameters": 1},
            },
            {_at("ohm_inc_qf"), _at("stebbs", "parameters")},
            id="malformed OHMIncQF value",
        ),
        pytest.param(
            {
                "kdown_split_method": {
                    "constant": {"sw_dn_direct_frac": 0.3},
                    "unexpected": 1,
                },
                "sw_dn_direct_frac": 0.5,
                "snow": 1,
                "snowuse": 0,
            },
            {_at("sw_dn_direct_frac"), _at("snow_use")},
            id="malformed split block",
        ),
        pytest.param(
            {"stebbs": 7, "setpointmethod": 1, "setpoint": 2, "snow": 1, "snowuse": 0},
            {_at("stebbs", "setpoint"), _at("snow_use")},
            id="malformed STEBBS master",
        ),
    ],
)
def test_a_malformed_value_hides_no_clash(physics, expected_options) -> None:
    found = find_spelling_clashes({"model": {"physics": physics}})
    assert {clash.option for clash in found} == expected_options


# -- the loader and the validator keep the same spelling ---------------------

# Each case: the keys given, and the spelling both keep (None: neither keeps any).
_PHYSICS_KEY_SETS = {
    "three flat capacitance spellings": (
        ("capacitance", "rcmethod", "outer_cap_fraction"),
        "capacitance",
    ),
    "flat capacitance and its fused name": (("capacitance", "rcmethod"), "capacitance"),
    "flat capacitance and its dev2 name": (
        ("capacitance", "outer_cap_fraction"),
        "capacitance",
    ),
    "two legacy capacitance names": (("rcmethod", "outer_cap_fraction"), None),
    "setpoint and its legacy name": (("setpoint", "setpointmethod"), "setpoint"),
    "three spellings of snow": (("snow", "snow_use", "snowuse"), "snow"),
    "two legacy storage heat names": (
        ("storageheatmethod", "storage_heat_method"),
        None,
    ),
    "flat OHMIncQF names": (("ohm_inc_qf", "ohmincqf"), "ohm_inc_qf"),
}


def _loader_clash(physics) -> SpellingClash | None:
    with warnings.catch_warnings():
        warnings.simplefilter("ignore", DeprecationWarning)
        try:
            ModelPhysics(**physics)
        except ValidationError as error:
            raised = error.errors()[0]["ctx"]["error"]
            assert isinstance(raised, SpellingClashError)
            # Raised from the ranking, not by a fold's own check.
            assert raised.clash is not None
            return raised.clash
    return None


@pytest.mark.parametrize(
    ("keys", "kept"), list(_PHYSICS_KEY_SETS.values()), ids=list(_PHYSICS_KEY_SETS)
)
def test_loader_and_validator_keep_the_same_spelling_in_any_order(keys, kept) -> None:
    for order in itertools.permutations(keys):
        physics = dict.fromkeys(order, 1)
        (found,) = find_spelling_clashes({"model": {"physics": physics}})
        assert _loader_clash(physics).rebased(_PHYSICS) == found
        assert found.kept == (None if kept is None else _at(kept))


@pytest.mark.parametrize(
    ("document", "expected"),
    list(_PHYSICS_DOCUMENTS.values()),
    ids=list(_PHYSICS_DOCUMENTS),
)
def test_the_loader_raises_the_first_clash_the_validator_finds(
    document, expected
) -> None:
    physics = document["model"]["physics"]
    found = find_spelling_clashes(document)
    raised = _loader_clash(copy.deepcopy(physics))
    if not found:
        assert raised is None
    else:
        assert raised.rebased(_PHYSICS) == found[0]


def test_the_loader_message_names_every_spelling_and_the_one_kept() -> None:
    with pytest.raises(ValidationError) as info:
        ModelPhysics(snow=1, snowuse=0, snow_use=1)
    message = str(info.value)
    assert "'snow', 'snowuse' and 'snow_use' are all present" in message
    assert "Use only 'snow'." in message


def test_the_loader_message_names_the_current_spelling_when_none_is_kept() -> None:
    with pytest.raises(ValidationError) as info:
        ModelPhysics(rcmethod=1, outer_cap_fraction=1)
    assert "Neither is the current spelling. Use only 'stebbs.capacitance'." in str(
        info.value
    )


# -- outside model.physics --------------------------------------------------


def test_a_raw_rename_records_every_clash_in_one_pass() -> None:
    clashes: list[SpellingClash] = []
    data = {
        "a": {"irrfrac": 0.1, "irrigation_fraction": 0.2},
        "b": [{"soildepth": 1, "soil_depth": 2}],
    }
    result = rename_keys_recursive(data, RAW_YAML_FIELD_RENAMES, clashes=clashes)
    assert result == {"a": {"irrigation_fraction": 0.2}, "b": [{"soil_depth": 2}]}
    assert [clash.set_aside for clash in clashes] == [
        (("a", "irrfrac"),),
        (("b", 0, "soildepth"),),
    ]


def test_without_a_list_the_raw_rename_still_raises() -> None:
    with pytest.raises(SpellingClashError):
        rename_keys_recursive({"irrfrac": 1, "irrigation_fraction": 2})


# -- every model's rename chain follows the raw rename's rule ------------------


def _chain_ids():
    return list(MODEL_RENAME_CHAINS)


def _finals(tables) -> dict[str, str]:
    """Where each name leads when the tables are applied in turn."""
    finals = {}
    for key in {key for table in tables for key in table}:
        name = key
        for table in tables:
            name = table.get(name, name)
        finals[key] = name
    return finals


@pytest.mark.parametrize("model", _chain_ids())
def test_a_model_chain_and_the_raw_rename_agree_on_every_name(model) -> None:
    chain = _finals(MODEL_RENAME_CHAINS[model])
    for key, final in chain.items():
        assert RAW_YAML_FIELD_RENAMES.get(key, key) == final, key


@pytest.mark.parametrize("model", _chain_ids())
def test_a_model_chain_and_the_raw_rename_keep_the_same_spelling(model) -> None:
    tables = MODEL_RENAME_CHAINS[model]
    chain = _finals(tables)
    spellings: dict[str, set[str]] = {}
    for key, final in chain.items():
        spellings.setdefault(final, {final}).add(key)
    for final, keys in spellings.items():
        for given in (keys, keys - {final}):
            if len(given) < 2:
                continue
            values = dict.fromkeys(sorted(given), 1)
            raw: list[SpellingClash] = []
            rename_keys_recursive(values, RAW_YAML_FIELD_RENAMES, clashes=raw)
            assert _as_sets(rename_chain_clashes(values, tables)) == _as_sets(raw)


def _model_clash(model_class, values) -> SpellingClash:
    with warnings.catch_warnings():
        warnings.simplefilter("ignore", DeprecationWarning)
        with pytest.raises(ValidationError) as info:
            model_class(**values)
    raised = info.value.errors()[0]["ctx"]["error"]
    assert isinstance(raised, SpellingClashError)
    return raised.clash


@pytest.mark.parametrize(
    ("model_class", "chain"),
    [
        (ArchetypeProperties, ARCHETYPEPROPERTIES_RENAME_CHAIN),
        (StebbsProperties, STEBBSPROPERTIES_RENAME_CHAIN),
        (SnowParams, SNOWPARAMS_RENAME_CHAIN),
    ],
    ids=["archetype", "STEBBS properties", "snow"],
)
def test_a_model_keeps_the_current_name_whichever_table_meets_it_first(
    model_class, chain
) -> None:
    composed = _finals(chain)
    spellings: dict[str, list[str]] = {}
    for key, final in composed.items():
        spellings.setdefault(final, []).append(key)
    final, legacy = next(
        (final, keys) for final, keys in sorted(spellings.items()) if len(keys) >= 2
    )
    given = [*legacy[:2], final]
    for order in itertools.permutations(given):
        clash = _model_clash(model_class, dict.fromkeys(order, 1))
        assert clash.kept == (final,)
        assert set(clash.set_aside) == {(key,) for key in legacy[:2]}
    clash = _model_clash(model_class, dict.fromkeys(legacy[:2], 1))
    assert clash.kept is None
