"""The engine refuses a numeric option code with the loader's own reason (gh#2914).

Each number is given to ``SUEWSConfig.from_dict`` and, in an otherwise
resolved document, to the engine's reader. Both must refuse it, and the
engine's message must hold the sentence of the loader.
"""

from __future__ import annotations

import copy
from importlib import import_module
import json
import re

import pytest

import supy as sp
from supy.data_model import SUEWSConfig
from supy.data_model.core.physics_families import (
    MODEL_PHYSICS_ENUM_FIELDS,
    PHYSICS_FAMILIES,
    PHYSICS_PUBLIC_KEY_ALIASES,
    STEBBS_PHYSICS_ENUM_FIELDS,
)
from supy.data_model.core.physics_written import WRITTEN_FORMS

_run_rust = import_module("supy._run_rust")

pytestmark = [
    pytest.mark.native,
    pytest.mark.rust,
    pytest.mark.core,
    pytest.mark.contract("C-VALID", "C-STRICT"),
]

# The scheme that reads an option the sample leaves unread.
CONTEXT = {
    "ehc_surface_coupling": {"storage_heat": "ehc"},
    "control_ehc_stability": {"storage_heat": "ehc", "ehc_surface_coupling": "implicit"},
    "ohm_inc_qf": {"storage_heat": "ohm"},
}


@pytest.fixture(scope="module")
def sample():
    sim = sp.SUEWSSimulation.from_sample_data()
    forcing = sim._df_forcing.iloc[:1]
    return {
        "rust": _run_rust._check_rust_available(),
        "document": _run_rust._engine_document(sim.config),
        "forcing": _run_rust._prepare_forcing_block(forcing).ravel(order="C").tolist(),
    }


def _with_option(document: dict, field: str, value) -> dict:
    """Return a copy of *document* that gives *field* in a scheme that reads it."""
    document = copy.deepcopy(document)
    physics = document["model"]["physics"]
    if field in STEBBS_PHYSICS_ENUM_FIELDS:
        physics["stebbs"].update({"enabled": True, field: value})
        return document
    if field == "storage_heat":
        physics["ohm_inc_qf"] = "exclude"
    physics.update(CONTEXT.get(field, {}))
    for key, name in PHYSICS_PUBLIC_KEY_ALIASES.items():
        if name == field:
            physics.pop(key, None)
    physics[field] = value
    return document


def _run_engine(sample: dict, document: dict):
    return sample["rust"].run_suews_multi(
        [json.dumps(document)], sample["forcing"], 1, 1
    )


def _numbers(field: str) -> list[int]:
    """Return the codes of *field* and numbers around and between them."""
    codes = set(WRITTEN_FORMS[field])
    beyond = {-1, max(codes) + 1, 9999}
    gaps = sorted(set(range(max(codes))) - codes)[:4]
    return sorted({*codes, *beyond, *gaps})


def _loader_reason(message: str) -> str:
    """Return the part of the loader's *message* that names the option."""
    _, listed, forms = message.partition("Option codes are no longer read")
    if listed:
        return listed + forms
    return re.search(r"Value error, (.*?) \[type=", message, re.DOTALL)[1]


@pytest.mark.parametrize("field", [*MODEL_PHYSICS_ENUM_FIELDS, *STEBBS_PHYSICS_ENUM_FIELDS])
def test_engine_refuses_every_number_the_loader_refuses(sample, field):
    for number in _numbers(field):
        document = _with_option(sample["document"], field, number)
        with pytest.raises(ValueError) as loader:
            SUEWSConfig.from_dict(copy.deepcopy(document))
        with pytest.raises(RuntimeError) as engine:
            _run_engine(sample, document)

        assert _loader_reason(str(loader.value)) in str(engine.value), number


@pytest.mark.parametrize("given", [-1, 9999, 2.5, None, "x"])
@pytest.mark.parametrize(
    ("field", "family"),
    [(field, family) for field, families in PHYSICS_FAMILIES.items() for family in families],
)
def test_engine_refuses_a_family_tag_that_names_no_option(sample, field, family, given):
    document = _with_option(sample["document"], field, {family: {"value": given}})
    with pytest.raises(ValueError) as loader:
        SUEWSConfig.from_dict(copy.deepcopy(document))
    with pytest.raises(RuntimeError) as engine:
        _run_engine(sample, document)

    assert _loader_reason(str(loader.value)) in str(engine.value)


@pytest.mark.parametrize(
    ("field", "value"),
    [
        ("roughness_length_heat", True),
        ("emissions", {"heat": {"value": True}}),
        ("control_ehc_stability", True),
    ],
)
def test_engine_refuses_a_boolean_with_the_loader_choices(sample, field, value):
    document = _with_option(sample["document"], field, value)
    with pytest.raises(ValueError, match="boolean") as loader:
        SUEWSConfig.from_dict(document)
    with pytest.raises(RuntimeError) as engine:
        _run_engine(sample, document)
    assert str(loader.value) in str(engine.value)


@pytest.mark.parametrize(
    ("field", "state"),
    [("snow_use", False), ("snow_use", True), ("control_ehc_stability", False)],
)
def test_engine_reads_an_own_state_written_as_a_boolean(sample, field, state):
    """YAML turns an unquoted ``off`` into ``false``; both readers take it as the name."""
    document = _with_option(sample["document"], field, state)
    SUEWSConfig.from_dict(copy.deepcopy(document))
    assert _run_engine(sample, document)[0][3] == 1
