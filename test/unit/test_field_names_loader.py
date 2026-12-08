"""The loader reads its old spellings from the field-name ledger (#2690).

Each data-model class whose ``mode="before"`` validators used to apply rename
tables from ``field_renames.py`` now calls
:func:`~supy.data_model.core.field_names.rename_old_spellings`, and
:meth:`SUEWSConfig._prepare_raw_input` refuses a document that spells one field
two ways before any validator runs. These tests assert on the loaded model at
the public entry points (``SUEWSConfig.from_yaml``, ``SUEWSConfig(**dict)``,
``suews validate``) and on each class constructor.
"""

from __future__ import annotations

import ast
import copy
from importlib.resources import files
import json
from pathlib import Path
import warnings

from click.testing import CliRunner
import pytest
from test_field_names import LOADER_TABLES_BEFORE_THE_LEDGER
import yaml

from supy.cmd.validate_config import cli as validate_cli
from supy.data_model.core.config import SUEWSConfig
import supy.data_model.core.field_names as fn

pytestmark = [pytest.mark.unit, pytest.mark.cfg, pytest.mark.contract("C-MIGRATE")]

_ROOT = Path(__file__).parents[2]
_CORE = _ROOT / "src/supy/data_model/core"

# The classes whose own validators call ``rename_old_spellings``; their
# subclasses inherit the call. Before the ledger these applied the tables in
# ``test_field_names.LOADER_TABLES_BEFORE_THE_LEDGER``.
_RENAMING_CLASSES = {
    "ArchetypeProperties",
    "BuildingLayer",
    "CO2Params",
    "DectrProperties",
    "EvetrProperties",
    "LAIParams",
    "ModelPhysics",
    "SnowParams",
    "StebbsProperties",
    "SurfaceProperties",
    "VegetatedSurfaceProperties",
}

# Old spellings the loader honours now and dropped or refused before: the dict
# route (``SUEWSConfig(**data)``) kept the class default and said nothing, and
# ``from_yaml`` refused them as unknown keys. Each names (class, old, today).
_NEWLY_HONOURED = {
    ("ArchetypeProperties", "Wallx1", "fraction_heat_capacity_wall_external"),
    ("ArchetypeProperties", "Roofx1", "fraction_heat_capacity_roof_external"),
    ("StebbsProperties", "DeepSoilTemperature", "temperature_air_annual_mean"),
    (
        "StebbsProperties",
        "IndoorAirStartTemperature",
        "temperature_air_indoor_initial",
    ),
    (
        "StebbsProperties",
        "OutdoorAirStartTemperature",
        "temperature_air_outdoor_initial",
    ),
    ("ModelPhysics", "diagmethod", "roughness_sublayer"),
    ("ModelPhysics", "localclimatemethod", "roughness_sublayer_level"),
}


_SAMPLE = yaml.safe_load(
    files("supy")
    .joinpath("sample_data", "sample_config.yml")
    .read_text(encoding="utf-8")
)


def _sample() -> dict:
    """Return a private copy of the sample configuration."""
    return copy.deepcopy(_SAMPLE)


def _renames(owner: str) -> bool:
    cls = fn._model_classes()[owner]
    return any(base.__name__ in _RENAMING_CLASSES for base in cls.__mro__)


def _write(tmp_path: Path, document: dict, name: str = "config.yml") -> Path:
    path = tmp_path / name
    path.write_text(yaml.safe_dump(document, sort_keys=False), encoding="utf-8")
    return path


def _dump(config: SUEWSConfig) -> dict:
    return {
        key: value
        for key, value in config.model_dump(mode="json").items()
        if not key.startswith("_")
    }


def _spell(node: dict, new: str, old: str) -> None:
    """Write *node*'s *new* key as *old*, keeping its place in the mapping."""
    items = list(node.items())
    node.clear()
    node.update((old if key == new else key, value) for key, value in items)


def _cases():
    """Yield (owner, location, old, today) for every old spelling the sample can carry.

    One case per old spelling and class: the first node of that class in the
    sample that writes the spelling's field under today's name.
    """
    seen = set()
    for owner, where, node in fn.nodes(_SAMPLE):
        if not _renames(owner):
            continue
        for old, new in fn.old_spellings(owner).items():
            if (owner, old) in seen or new not in node or old in node:
                continue
            if fn.holds_block(owner, new, node[new]):
                continue  # a fold moves the old switch into the block
            seen.add((owner, old))
            yield owner, where, old, new


_CASES = list(_cases())
# The sample's nodes by (class, location); each test copies the one it needs.
_NODES = {(owner, where): node for owner, where, node in fn.nodes(_SAMPLE)}


def test_every_renaming_class_is_exercised():
    owners = {owner for owner, *_ in _CASES}
    exercised = {
        base.__name__ for owner in owners for base in fn._model_classes()[owner].__mro__
    }
    assert exercised >= _RENAMING_CLASSES
    assert len(_CASES) > 200


@pytest.mark.parametrize(("owner", "where", "old", "new"), _CASES)
def test_each_old_spelling_builds_the_same_object(owner, where, old, new):
    """The class built from the old spelling equals the one built from today's."""
    node = _NODES[owner, where]
    cls = fn._model_classes()[owner]
    reference = cls(**copy.deepcopy(node))
    renamed = copy.deepcopy(node)
    _spell(renamed, new, old)
    with warnings.catch_warnings(record=True) as caught:
        warnings.simplefilter("always")
        built = cls(**renamed)
    assert built.model_dump() == reference.model_dump()
    named = [
        str(w.message)
        for w in caught
        if issubclass(w.category, DeprecationWarning) and f"'{old}'" in str(w.message)
    ]
    assert named == [f"{owner}: field '{old}' is deprecated, use '{new}' instead."]


@pytest.mark.parametrize(("owner", "old", "new"), sorted(_NEWLY_HONOURED))
def test_newly_honoured_spellings_load_their_value(tmp_path, owner, old, new):
    """The value written under the old spelling is the value loaded, on both routes."""
    document = _sample()
    node = next(n for o, _, n in fn.nodes(document) if o == owner and new in n)
    value = node[new]
    if isinstance(value, dict) and isinstance(value.get("value"), (int, float)):
        value = {**value, "value": value["value"] + 0.25}
    node[new] = value
    expected = SUEWSConfig.from_yaml(str(_write(tmp_path, document, "today.yml")))
    _spell(node, new, old)
    path = _write(tmp_path, document, "old.yml")
    with pytest.warns(DeprecationWarning, match=f"'{old}' is deprecated"):
        from_yaml = SUEWSConfig.from_yaml(str(path))
    with pytest.warns(DeprecationWarning, match=f"'{old}' is deprecated"):
        from_dict = SUEWSConfig(**copy.deepcopy(document))
    assert _dump(from_yaml) == _dump(expected)
    assert _dump(from_dict) == _dump(expected)


_CLASHES = {
    "physics": (
        ("model", "physics"),
        "net_radiation",
        "netradiationmethod",
        "More than one spelling of a field at model.physics: 'net_radiation' "
        "(newer spelling) and 'netradiationmethod' (old spelling, replaced at "
        "schema 2026.5) name the same field (remove 'netradiationmethod').",
    ),
    "archetype": (
        ("sites", 0, "properties", "building_archetype"),
        "fraction_heat_capacity_wall_external",
        "Wallx1",
        "More than one spelling of a field at "
        "sites[0].properties.building_archetype: "
        "'fraction_heat_capacity_wall_external' (newer spelling) and 'Wallx1' "
        "(old spelling, replaced at schema 2026.1) name the same field "
        "(remove 'Wallx1').",
    ),
}


def _clash_document(case: str) -> dict:
    path, new, old, _ = _CLASHES[case]
    document = _sample()
    node = document
    for step in path:
        node = node[step]
    node[old] = copy.deepcopy(node[new])
    return document


@pytest.mark.parametrize("case", sorted(_CLASHES))
def test_from_yaml_refuses_two_spellings_naming_their_roles(tmp_path, case):
    path = _write(tmp_path, _clash_document(case))
    with pytest.raises(fn.SpellingClashError) as raised:
        SUEWSConfig.from_yaml(str(path))
    assert str(raised.value) == _CLASHES[case][3]
    (clash,) = raised.value.clashes
    assert {s.spelling: s.role for s in clash.spellings} == {
        _CLASHES[case][1]: "newer",
        _CLASHES[case][2]: "old",
    }


@pytest.mark.parametrize("case", sorted(_CLASHES))
def test_suews_validate_refuses_two_spellings_naming_their_roles(tmp_path, case):
    path = _write(tmp_path, _clash_document(case))
    result = CliRunner().invoke(
        validate_cli, ["--dry-run", "--format", "json", str(path)]
    )
    assert result.exit_code != 0
    messages = [e["message"] for e in json.loads(result.stdout)["errors"]]
    assert _CLASHES[case][3] in messages


def test_the_dict_route_refuses_two_spellings_too():
    with pytest.raises(ValueError, match="'netradiationmethod' \\(old spelling"):
        SUEWSConfig(**_clash_document("physics"))


def test_the_loader_reads_no_rename_table():
    """No loader module names a table the loader applied before the ledger.

    The tables stay in ``field_renames.py`` for their other readers (the
    converter, the key pre-check, the documentation and the Rust alias lint)
    until later steps of #2690. The only references left in the loader
    modules are the two bridge column maps, which map today's names back to
    the DataFrame columns and rename nothing on load.
    """
    allowed = {
        ("ArchetypeProperties", "_ARCHETYPE_LEGACY_COL_NAMES"): {
            "ARCHETYPEPROPERTIES_RENAMES"
        },
        ("StebbsProperties", "_STEBBS_LEGACY_COL_NAMES"): {"STEBBSPROPERTIES_RENAMES"},
    }
    found = {}
    for path in sorted(_CORE.glob("*.py")):
        if path.name == "field_renames.py":
            continue
        tree = ast.parse(path.read_text(encoding="utf-8"))
        for cls in (n for n in ast.walk(tree) if isinstance(n, ast.ClassDef)):
            for stmt in cls.body:
                target = getattr(stmt, "target", None)
                attribute = getattr(target, "id", None)
                for node in ast.walk(stmt):
                    if isinstance(node, ast.Name) and (
                        node.id in LOADER_TABLES_BEFORE_THE_LEDGER
                        or node.id == "apply_field_renames"
                    ):
                        found.setdefault((cls.name, attribute), set()).add(node.id)
    assert found == allowed
    renames = (_CORE / "field_renames.py").read_text(encoding="utf-8")
    assert "def apply_field_renames" not in renames
