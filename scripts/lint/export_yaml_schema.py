#!/usr/bin/env python3
"""Write down the YAML configuration schema that a SuPy source tree defines.

Usage
-----
    python scripts/lint/export_yaml_schema.py TREE OUTPUT

Writes a JSON object to OUTPUT. For each YAML path, such as
`sites.properties.lat`, it holds the lines that describe the path: type,
options, default, unit, limits. Further entries say how a file names the
physics options and which codes the names stand for.
`check_schema_version_bump.py` compares two of these objects.

The lines come from Pydantic's JSON Schema of `SUEWSConfig`, with what a YAML
file notices and that schema omits: the defaults that a factory makes, whether
a block refuses unknown keys, and the public name of a field. What only informs
a reader is left out: titles, descriptions, notes. So are the declarations of
when a field is read or required, which only `suews validate` uses.

What the loader decides in code does not show, such as the old names that it
still takes, the keys `scheme`, `ldown` and `variant` of a physics option, and
its refusal of an option that is given as a number. Pydantic also omits a few
settings, such as strict mode, `allow_inf_nan` and the key type of a mapping.
A number counts as it is written, so `0` and `0.0` are two defaults.

SuPy is imported from the source in TREE with the running interpreter: its
dependencies must be installed, a build is not needed.
"""

from __future__ import annotations

from collections.abc import Mapping
from importlib import import_module
import json
from pathlib import Path
import sys
from types import ModuleType
from typing import Any

from pydantic import TypeAdapter
from pydantic.json_schema import GenerateJsonSchema

sys.path.insert(0, str(Path(__file__).resolve().parents[1] / "suews"))

from source_lane_bootstrap import activate

# Keywords whose value is another schema, or a list of them.
_NESTED = ("anyOf", "items", "additionalProperties")

# Keywords that change neither which files load nor what their values mean.
_LEFT_OUT = frozenset({
    "$defs",
    "authored_when",
    "default_description",
    "depends_on",
    "description",
    "display_name",
    "formula",
    "internal_only",
    "label",
    "note",
    "provides_to",
    "range_description",
    "read_when",
    "read_when_fields",
    "required_when",
    "required_when_fields",
    "title",
})


class Schema(GenerateJsonSchema):
    """Pydantic's JSON Schema, with factory defaults and closed blocks."""

    def default_schema(self, schema: Any) -> dict[str, Any]:
        """Give the default, also one that a factory makes.

        If it is a block, values that equal the block's own defaults are left
        out: these have their own paths.
        """
        factory = schema.get("default_factory")
        default = factory() if factory else schema["default"]
        default = TypeAdapter(Any).dump_python(
            default, mode="json", exclude_defaults=True
        )
        return super().default_schema({**schema, "default": default})

    def model_schema(self, schema: Any) -> dict[str, Any]:
        """Add what the model does with keys it does not know."""
        exported = super().model_schema(schema)
        exported["extra"] = schema["cls"].model_config.get("extra", "ignore")
        return exported


def statements(
    schema: Mapping[str, Any], public_names: Mapping[str, Mapping[str, str]]
) -> dict[str, list[str]]:
    """Return what `schema` says about each YAML path, as lines of JSON.

    `public_names` gives, for a model, the public name of a field where the
    model uses another one.
    """
    found: dict[str, list[str]] = {}

    def visit(node: Mapping[str, Any], path: str) -> None:
        names: Mapping[str, str] = {}
        if "$ref" in node:
            model = node["$ref"].rpartition("/")[2]
            names = public_names.get(model, {})
            node = {**schema["$defs"][model], **node}
            del node["$ref"]
        kept = {}
        for keyword, value in node.items():
            if keyword == "properties":
                for name, field in value.items():
                    public = names.get(name, name)
                    visit(field, f"{path}.{public}" if path else public)
            elif keyword in _NESTED and isinstance(value, (dict, list)):
                for branch in value if isinstance(value, list) else [value]:
                    visit(branch, path)
            elif keyword == "conditional_unit":
                for option, unit in value["cases"].items():
                    visit(unit, f"{path}.{value['selector_field']}={option}")
            elif keyword in {"enum", "required"}:
                kept[keyword] = sorted(value, key=lambda v: (str(type(v)), v))
            elif keyword not in _LEFT_OUT:
                kept[keyword] = value
        line = json.dumps(kept, sort_keys=True)
        if '"$ref"' in line:
            raise ValueError(f"{path}: a definition behind an unknown keyword: {line}")
        found.setdefault(path, []).append(line)

    visit(schema, "")
    return found


def _lines(table: object, prefix: str = "") -> list[str]:
    """Return a table as lines, one for each entry of it and of its subtables."""
    if isinstance(table, Mapping):
        return [
            line
            for key, value in table.items()
            for line in _lines(value, f"{prefix}{key}: ")
        ]
    return [f"{prefix}{json.dumps(table, default=sorted)}"]


def option_names(
    families: ModuleType, orthogonal: ModuleType, written: ModuleType
) -> dict[str, list[str]]:
    """Return how a file names the physics options, with their codes.

    An option can also be given as a block, such as
    `net_radiation: {narp: {ldown: air}}`. The keys, names and codes of the
    blocks are constants of `orthogonal`, which reads them, and `written`, which
    writes them. All are given as they stand, so a constant with a new name
    counts as a change.
    """
    tables: dict[str, Any] = {
        f"option names of {field}": {
            name: families.resolve_scalar_name(field, name)
            for name in families.accepted_physics_names(field)
        }
        for field in families.PHYSICS_ENUM_FIELDS
    }
    tables["PHYSICS_FAMILIES"] = families.PHYSICS_FAMILIES
    tables["REFUSED_CODES"] = families.REFUSED_CODES
    tables |= {
        name: value
        for name, value in {**vars(orthogonal), **vars(written)}.items()
        if name.isupper()
        and not hasattr(families, name)
        and type(value) is not object  # a marker such as _MISSING
    }
    return {title: sorted(_lines(table)) for title, table in tables.items()}


def main() -> None:
    """Export the schema of the tree and to the file that the arguments name."""
    tree, output = map(Path, sys.argv[1:])
    activate(tree)
    core, families, orthogonal, written, ledger = (
        import_module(f"supy.data_model.core{name}")
        for name in (
            "",
            ".physics_families",
            ".physics_orthogonal",
            ".physics_written",
            ".field_names",
        )
    )

    public_names = {
        owner: {name: public for public, name in ledger.public_aliases(owner).items()}
        for owner in ledger.owners()
    }
    schema = core.SUEWSConfig.model_json_schema(schema_generator=Schema)
    export = {
        **statements(schema, public_names),
        **option_names(families, orthogonal, written),
    }
    output.write_text(json.dumps(export), encoding="utf-8")


if __name__ == "__main__":
    main()
