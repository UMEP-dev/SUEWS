"""Generate the option table with which ``suews-engine`` refuses numeric codes.

The written form of each physics option is defined once, in
``supy.data_model.core.physics_written``. The Rust reader embeds the part it
needs as JSON when the bridge is compiled. The second file holds documents with
the message the Python loader gives for each, which the Rust tests compare with
their own.

Run from the repository root with the project venv active:
    python scripts/suews/gen_written_options.py
"""

import json
from pathlib import Path

from pydantic import ValidationError

from supy.data_model.core import (
    physics_families as families,
    physics_written as written,
)
from supy.data_model.core.model import ModelPhysics
from supy.data_model.core.physics_families import (
    MODEL_PHYSICS_ENUM_FIELDS,
    PHYSICS_FAMILIES,
    PHYSICS_PUBLIC_KEY_ALIASES,
    REFUSED_CODES,
    STEBBS_PHYSICS_ENUM_FIELDS,
    STEBBS_PUBLIC_KEY_ALIASES,
    UNNAMED_CODES,
)

REPO_ROOT = Path(__file__).resolve().parents[2]
LABEL = "2026.6.dev33"  # any label: only its presence changes the message


def _loader_message(field: str, code: int) -> str:
    """Return the reason the model gives for refusing a reserved or retired code."""
    try:
        ModelPhysics(**{field: {"value": code}})
    except ValidationError as error:
        (detail,) = error.errors()
        return detail["msg"].removeprefix("Value error, ")
    raise AssertionError(f"the model accepts {field}={code}, which has no written form")


def _option(field: str, aliases: dict[str, str]) -> dict:
    """Return the keys, forms and exceptions the reader needs for one option."""
    refused = REFUSED_CODES.get(field, ())
    own_states = written._BOOLEAN_STATES.get(field, ())
    return {
        "field": field,
        "keys": [field, *(key for key, name in aliases.items() if name == field)],
        "forms": {
            str(code): written._flow(form)
            for code, form in written.WRITTEN_FORMS[field].items()
            if code not in refused
        },
        "refused": {
            str(code): _loader_message(field, code)
            for code in sorted({*refused, *UNNAMED_CODES.get(field, ())})
        },
        "valid_names": families._valid_names(field),
        "families": {
            family: sorted(codes)
            for family, codes in PHYSICS_FAMILIES.get(field, {}).items()
        },
        "boolean_alternatives": written.boolean_alternatives(field),
        "own_states": list(own_states),
    }


def written_options() -> str:
    """Return the table as the text of the JSON file."""
    table = {
        "include_qf_keys": list(written._STORAGE_HEAT_QF_KEYS),
        "physics": [
            _option(field, PHYSICS_PUBLIC_KEY_ALIASES)
            for field in MODEL_PHYSICS_ENUM_FIELDS
        ],
        "stebbs": [
            _option(field, STEBBS_PUBLIC_KEY_ALIASES)
            for field in STEBBS_PHYSICS_ENUM_FIELDS
        ],
    }
    return json.dumps(table, indent=1) + "\n"


def _physics(give) -> dict:
    """Give every option of both blocks the value ``give(field, last code)``."""
    physics: dict = {"stebbs": {}}
    for field, forms in written.WRITTEN_FORMS.items():
        block = physics["stebbs"] if field in STEBBS_PHYSICS_ENUM_FIELDS else physics
        block[field] = give(field, max(forms))
    return physics


def _documents() -> dict[str, dict]:
    """Return the ``model.physics`` blocks to compare, by the case they stand for."""
    ref = {"desc": "site survey"}
    return {
        "every option as a bare code": _physics(lambda _, code: code),
        "every option as a wrapped code": _physics(
            lambda _, code: {"value": code, "ref": ref}
        ),
        "every option by name": _physics(
            lambda field, code: written.WRITTEN_FORMS[field][code]
        ),
        "whole float": {"stability": 3.0},
        "code under a family tag": {
            "net_radiation": {"narp": {"value": 3}},
            "storage_heat": {"dyohm": {"value": 6, "ref": ref}},
        },
        "code of another family": {"net_radiation": {"narp": {"value": 1001}}},
        "public spellings": {"snow": 1, "leaf_area_index": {"value": 0}},
        "include_qf": {"storage_heat": {"ohm": {"include_qf": 1}}},
        "include_qf wrapped": {"storage_heat": {"ohm": {"include_qf": {"value": 0}}}},
        "include_qf quoted": {"storage_heat": {"ohm": {"include_qf": "1"}}},
        "include_qf by name": {"storage_heat": {"ohm": {"include_qf": True}}},
        "own state as a boolean": {"snow_use": False, "control_ehc_stability": False},
        "other booleans": {"stability": True, "control_ehc_stability": True},
        "wrapped boolean": {"emissions": {"value": True, "ref": ref}},
        "wrapped heat": {"emissions": {"heat": {"value": True}}},
        "family boolean": {"storage_heat": {"ohm": {"value": True}}},
        "no code zero": {"roughness_length_heat": False},
        "inactive selector": {"stebbs": {"enabled": False, "setpoint": True}},
        "reserved and retired codes": {
            "stability": 0,
            "roughness_length_momentum": 5,
            "storage_heat": 3,
        },
        "never a code": {"stability": 99, "emissions": -1, "water_use": 0.5},
    }


def refusal_cases() -> str:
    """Return each document with the message of the Python loader, or null."""
    cases = []
    for name, physics in _documents().items():
        for label in (LABEL, None):
            document = {"schema_version": label, "model": {"physics": physics}}
            try:
                written.refuse_boolean_options(document)
                written.refuse_numeric_option_codes(document)
                message = None
            except ValueError as error:
                message = str(error)
            cases.append({"case": name, "document": document, "message": message})
    return json.dumps(cases, indent=1) + "\n"


OUTPUTS = {
    REPO_ROOT / "src/suews_bridge/src/written_options.json": written_options,
    REPO_ROOT / "test/fixtures/bridge/option_code_refusals.json": refusal_cases,
}


def main() -> None:
    """Write both files from the current data model."""
    for path, content in OUTPUTS.items():
        path.write_text(content(), encoding="utf-8")
        print(f"Wrote {path.relative_to(REPO_ROOT)}")


if __name__ == "__main__":
    main()
