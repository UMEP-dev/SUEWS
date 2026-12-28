"""Render the rulebook page that lists every configuration field and its checks.

The page is the configuration side of the validator: for each field the schema
declares, its type and limits, when the model reads it, and the rules that
judge it, and how its value is worked out where it can come from elsewhere.
The tables come from what the code already declares: the data model, its
``read_when`` conditions, the ``judges_alone``, ``judges_together`` and
``judges_on_load`` declarations of the rule catalogue (gh#3062), the register
of defaults worked out when a field is omitted, and the parameter relations
(gh#2787).

``generate_rulebook_rst.py`` writes the page with the rest of the rulebook.
"""

from __future__ import annotations

from collections.abc import Callable, Collection, Iterable, Mapping
from dataclasses import dataclass, replace
from enum import Enum
from functools import cache
import re
from types import UnionType
from typing import Annotated, Any, Literal, Union, get_args, get_origin

from pydantic import BaseModel
from pydantic.fields import FieldInfo

from supy.data_model.core.physics_families import public_model_physics_key
from supy.data_model.core.physics_written import (
    WRITTEN_FORMS,
    describe_options,
    readable_forms,
)
from supy.data_model.core.read_when import IRRIGATION_WEEKDAYS, format_threshold
from supy.data_model.core.resolution import get_default_registry
from supy.data_model.validation.catalogue import RuleMetadata
from supy.data_model.validation.derived_fields import (
    DERIVED_BY_DEFAULT,
    derived_default,
)
from supy.data_model.validation.read_conditions import (
    ALWAYS,
    NEVER,
    Atom,
    Condition,
    FieldNode,
    compile_activation_graph,
)

PAGE_LABEL = "validation-rulebook-field-coverage"
PAGE_TITLE = "Checks by configuration field"

_LAND_COVER = "sites.*.properties.land_cover"
_SURFACES = ("paved", "bldgs", "evetr", "dectr", "grass", "bsoil", "water")

_BOUNDS = {"gt": ">", "ge": ">=", "lt": "<", "le": "<="}
_LENGTHS = {"min_length": "at least", "max_length": "at most"}


@dataclass(frozen=True)
class FieldCoverage:
    """What the code declares about one configuration field.

    ``limits`` is empty where the field takes any value of its type. A field
    whose type is a fixed set of values has that set as its limit.
    ``worked_out`` is empty where the value only ever comes from the field.
    """

    path: str
    type_text: str
    limits: str
    condition: Condition
    internal: bool
    alone: tuple[str, ...]
    together: tuple[str, ...]
    worked_out: str

    @property
    def read(self) -> bool:
        """Whether some configuration makes the model read the field."""
        return self.condition != NEVER

    @property
    def unguarded(self) -> bool:
        """Whether the model may read the field and nothing limits or judges it."""
        return self.read and not (self.limits or self.alone or self.together)


@dataclass(frozen=True)
class TableRow:
    """Fields that differ only in the blocks that hold them, shown as one row."""

    paths: tuple[str, ...]
    pattern: str
    cells: tuple[str, ...]


# --- what the schema declares ---------------------------------------------


@cache
def _field_nodes() -> Mapping[str, FieldNode]:
    """Return the schema positions that hold a value, in schema order.

    A ``ref`` block holds the source of a value, not a value the model uses.
    """
    nodes = compile_activation_graph().nodes
    holders = {node.parent for node in nodes.values()}
    return {
        path.replace("[*]", ".*"): node
        for path, node in nodes.items()
        if path not in holders and "ref" not in path.split(".")
    }


def _arms(annotation: Any) -> list[Any]:
    """Return the types *annotation* accepts, value wrappers and None removed."""
    if get_origin(annotation) is Annotated:
        return _arms(get_args(annotation)[0])
    if get_origin(annotation) in {Union, UnionType}:
        arms = [arm for arg in get_args(annotation) for arm in _arms(arg)]
        return list(dict.fromkeys(arms))
    if annotation is type(None):
        return []
    if isinstance(annotation, type) and issubclass(annotation, BaseModel):
        held = annotation.__pydantic_generic_metadata__.get("args", ())
        return [arm for arg in held for arm in _arms(arg)]
    return [annotation]


def _type_text(arm: Any) -> str:
    """Return one accepted type in plain words."""
    if get_origin(arm) is list:
        held = " or ".join(map(_type_text, _arms(get_args(arm)[0])))
        return f"list ({held})"
    if get_origin(arm) is dict:
        held = " or ".join(map(_type_text, _arms(get_args(arm)[1])))
        return f"one entry per time of day ({held})"
    if get_origin(arm) is Literal or (isinstance(arm, type) and issubclass(arm, Enum)):
        return "option"
    return {float: "number", int: "whole number", bool: "true or false", str: "text"}[
        arm
    ]


def _options_text(arm: Any, name: str) -> str:
    """Return the fixed set of values *arm* gives the field, or an empty string.

    Options nested in a family, such as the net radiation schemes, are counted.
    A code that no file can name is left out.
    """
    if get_origin(arm) is Literal:
        options = list(get_args(arm))
    elif isinstance(arm, type) and issubclass(arm, Enum):
        options = (
            list(readable_forms(name).values())
            if name in WRITTEN_FORMS
            else [member.value for member in arm]
        )
    else:
        return "``true`` or ``false``" if arm is bool else ""
    if any(isinstance(option, Mapping) for option in options):
        return f"one of {len(options)} options"
    return "one of " + ", ".join(f"``{option}``" for option in options)


def _constraints(annotation: Any) -> list[Any]:
    """Return the constraints written inside *annotation* on the value itself.

    Those on the entries of a list or a profile are left to ``_entry_bounds``.
    """
    if get_origin(annotation) is Annotated:
        held, *metadata = get_args(annotation)
        own = [
            inner for item in metadata for inner in getattr(item, "metadata", [item])
        ]
        return own + _constraints(held)
    if get_origin(annotation) in {Union, UnionType}:
        held = get_args(annotation)
    elif isinstance(annotation, type) and issubclass(annotation, BaseModel):
        held = annotation.__pydantic_generic_metadata__.get("args", ())
    else:
        return []
    return [item for arg in held for item in _constraints(arg)]


def _bounds_text(constraints: Iterable[Any]) -> str:
    """Return the numeric, length and pattern limits among *constraints*.

    Raises
    ------
    ValueError
        If a constraint has no wording here, so that the page cannot omit it.
    """
    parts: list[str] = []
    for item in constraints:
        found = [
            f"``{sign} {getattr(item, name):g}``"
            for name, sign in _BOUNDS.items()
            if getattr(item, name, None) is not None
        ]
        found += [
            f"{word} {getattr(item, name)} entries"
            for name, word in _LENGTHS.items()
            if getattr(item, name, None) is not None
        ]
        if getattr(item, "pattern", None) is not None:
            found.append(f"pattern ``{item.pattern}``")
        if not found:
            raise ValueError(f"no wording for the field constraint {item!r}")
        parts += found
    return " and ".join(dict.fromkeys(parts))


def _entry_bounds(annotation: Any) -> str:
    """Return the limits placed on each entry of a list or a profile."""
    for arm in _arms(annotation):
        if get_origin(arm) in {list, dict} and (
            text := _bounds_text(_constraints(get_args(arm)[-1]))
        ):
            return f"each {text}"
    return ""


def _type_and_limits(name: str, info: FieldInfo) -> tuple[str, str]:
    """Return the type of the field *name* in words, and the limits it declares."""
    arms = _arms(info.annotation)
    types = list(dict.fromkeys(map(_type_text, arms)))
    # Options beside a free number or text do not limit what the field takes.
    options = [_options_text(arm, name) for arm in arms]
    limits = [
        "; ".join(dict.fromkeys(options)) if all(options) else "",
        _bounds_text([*info.metadata, *_constraints(info.annotation)]),
        _entry_bounds(info.annotation),
    ]
    return " or ".join(types), "; ".join(filter(None, limits))


def _is_internal(node: FieldNode) -> bool:
    extra = node.owner.model_fields[node.name].json_schema_extra
    return bool(isinstance(extra, dict) and extra.get("internal_only"))


def _writes_to(path: str, field: str) -> bool:
    """Whether *path* names *field* or an entry of it; ``*`` stands for any name."""
    named, needed = (re.findall(r"[^.\[\]]+", text) for text in (path, field))
    return len(named) >= len(needed) and all(
        "*" in pair or pair[0] == pair[1] for pair in zip(named, needed, strict=False)
    )


def _related_values(fields: Collection[str]) -> dict[str, list[str]]:
    """Return what the parameter relations say of each field they write.

    Raises
    ------
    ValueError
        If a path that a relation writes is not in or below one of *fields*,
        such as a whole block, so that the page cannot omit it.
    """
    found: dict[str, list[str]] = {}
    for relation in get_default_registry():
        written: dict[str, None] = {}
        for path in relation.writes:
            matches = [field for field in fields if _writes_to(path, field)]
            if not matches:
                raise ValueError(
                    f"parameter relation {relation.relation_id!r} writes {path!r}, "
                    "which names no field"
                )
            written.update(dict.fromkeys(matches))
        for field in written:
            found.setdefault(field, []).append(f"{relation.description.rstrip('.')}.")
    return found


def field_coverage(catalogue: Mapping[str, RuleMetadata]) -> list[FieldCoverage]:
    """Return every configuration field with its limits and the rules judging it.

    A rule that judges a whole block is not counted for the fields below it:
    it asks whether the block is there, or how many entries it holds.
    """
    alone: dict[str, list[str]] = {}
    together: dict[str, list[str]] = {}
    for rule_id, meta in sorted(catalogue.items()):
        for path in dict.fromkeys((*meta.judges_alone, *meta.judges_on_load)):
            alone.setdefault(path, []).append(rule_id)
        for path in meta.judges_together:
            together.setdefault(path, []).append(rule_id)
    related = _related_values(_field_nodes())
    rows: list[FieldCoverage] = []
    for path, node in _field_nodes().items():
        info = node.owner.model_fields[node.name]
        type_text, limits = _type_and_limits(node.name, info)
        model = node.owner.__name__
        source = derived_default(model, node.name) or DERIVED_BY_DEFAULT.get(
            model, {}
        ).get(node.name)
        rows.append(
            FieldCoverage(
                path=path,
                type_text=type_text,
                limits=limits,
                condition=node.condition,
                internal=_is_internal(node),
                alone=tuple(alone.get(path, ())),
                together=tuple(together.get(path, ())),
                worked_out=" ".join([
                    *([f"From {source}."] if source else []),
                    *related.get(path, ()),
                ]),
            )
        )
    return rows


def block_rules(catalogue: Mapping[str, RuleMetadata]) -> dict[str, tuple[str, ...]]:
    """Return the rules that judge a block itself, by the block's path."""
    fields = _field_nodes()
    found: dict[str, list[str]] = {}
    for rule_id, meta in sorted(catalogue.items()):
        for path in dict.fromkeys((*meta.judges_alone, *meta.judges_together)):
            if path not in fields:
                found.setdefault(path, []).append(rule_id)
    return {path: tuple(rules) for path, rules in sorted(found.items())}


# --- read conditions in words ----------------------------------------------


def _merge_atoms(atoms: Iterable[Atom]) -> frozenset[Atom] | None:
    """Join the tests on each switch into one; None where they exclude each other."""
    switches: dict[tuple[str, ...], Atom] = {}
    others: set[Atom] = set()
    for atom in atoms:
        if atom.domain is None:
            others.add(atom)
            continue
        allowed = (
            atom.operand if atom.op == "in" else atom.domain - atom.operand
        ) & atom.domain
        if atom.paths in switches:
            allowed &= switches[atom.paths].operand
        if not allowed:
            return None
        switches[atom.paths] = replace(atom, op="in", operand=frozenset(allowed))
    kept = {atom for atom in switches.values() if atom.operand != atom.domain}
    return frozenset(kept | others)


def _implies(narrow: frozenset[Atom], wide: frozenset[Atom]) -> bool:
    """Whether every configuration that meets *narrow* also meets *wide*."""
    return all(
        any(
            atom == test
            or (
                test.domain is not None
                and atom.paths == test.paths
                and atom.domain is not None
                and atom.operand <= test.operand
            )
            for atom in narrow
        )
        for test in wide
    )


def _simplified(condition: Condition) -> list[frozenset[Atom]]:
    """Return *condition* without the alternatives another one already covers."""
    merged = [atoms for atoms in map(_merge_atoms, condition) if atoms is not None]
    distinct = list(dict.fromkeys(merged))
    return [
        atoms
        for atoms in distinct
        if not any(other != atoms and _implies(atoms, other) for other in distinct)
    ]


def _own_name(path: str, field: str) -> str:
    """Write a setting of the surface that holds *field* as the surface's own."""
    parts = field.split(".")
    surface = parts[4] if field.startswith(f"{_LAND_COVER}.") else None
    prefix = f"{_LAND_COVER}.{surface}."
    return f"own {path[len(prefix) :]}" if path.startswith(prefix) else path


def _or(names: list[str]) -> str:
    """Join *names* as ``a, b or c``."""
    return " or ".join(filter(None, [", ".join(names[:-1]), names[-1]]))


def _switch_parts(atom: Atom) -> tuple[str, str]:
    """Name the options a switch test accepts, or those it leaves out if shorter."""
    block, _, name = atom.paths[0].removeprefix("model.physics.").rpartition(".")
    if name not in WRITTEN_FORMS:  # a text that names itself, such as ``utc``
        return atom.paths[0], f"is {_or(sorted(atom.operand))}"
    # An option no file can name cannot be the reader's, so it is not listed.
    left_out = atom.domain & set(readable_forms(name)) - atom.operand
    wordings = []
    for verb, codes in (("is", atom.operand), ("is not", left_out)):
        place, options = describe_options(name, sorted(codes))
        setting = f"{block}.{place}".lstrip(".")
        wordings.append((setting, f"{verb} {_or(list(map(str, options)))}"))
    return min(wordings, key=lambda parts: len(" ".join(parts)))


def _atom_parts(atom: Atom, field: str) -> tuple[str, str]:
    """Return the setting a test asks about, and what the test asks of it."""
    if atom.domain is not None and not atom.boolean:
        return _switch_parts(atom)
    names = [
        _own_name(path, field)
        .removeprefix("model.physics.")
        .removeprefix("sites.*.properties.")
        for path in atom.paths
    ]
    if atom.op in {"gt", "lt"}:
        bound = format_threshold(atom.operand)
        asked = f"{'>' if atom.op == 'gt' else '<'} {bound}"
    else:
        values = [
            str(value).lower() if atom.boolean else f"{value:g}"
            for value in sorted(atom.operand)
        ]
        asked = f"is {'not ' if atom.op == 'not_in' else ''}{_or(values)}"
    return " + ".join(names), asked


def _atom_text(atom: Atom, field: str) -> str:
    return " ".join(_atom_parts(atom, field))


def _any_of_text(rest: list[list[Atom]], field: str) -> str:
    """Join alternatives; several settings put to the same test share it."""
    if len(rest) > 1 and all(len(atoms) == 1 for atoms in rest):
        parts = [_atom_parts(atoms[0], field) for atoms in rest]
        if len({asked for _, asked in parts}) == 1:
            return f"any of {', '.join(name for name, _ in parts)} {parts[0][1]}"
    texts = [", and ".join(_atom_text(atom, field) for atom in atoms) for atoms in rest]
    return "; or ".join(texts)


def read_when_text(condition: Condition, field: str) -> str:
    """Return when the model may read *field*, in the words of the options."""
    if condition == NEVER:
        return "never"
    alternatives = _simplified(condition)
    if condition == ALWAYS or frozenset() in alternatives:
        return "always"
    shared = frozenset.intersection(*alternatives)

    def ordered(atoms: Iterable[Atom]) -> list[Atom]:
        return sorted(atoms, key=lambda a: (a.domain is None, a.paths, a.op))

    parts = [_atom_text(atom, field) for atom in ordered(shared)]
    rest = [ordered(atoms - shared) for atoms in alternatives]
    if all(rest):
        text = _any_of_text(rest, field)
        parts.append(f"({text})" if parts and "; or " in text else text)
    return ", and ".join(parts)


# --- the page ---------------------------------------------------------------

#: Fields of one block that a reader takes together.
_TOGETHER = (
    IRRIGATION_WEEKDAYS,
    ("working_day", "holiday"),
    ("a1", "a2", "a3"),
)


def _section_of(path: str) -> str:
    """Return the configuration block whose table lists the field at *path*."""
    parts = path.split(".")
    if parts[0] != "sites":
        return ".".join(parts[: min(2, len(parts) - 1)])
    depth = 4 if parts[2] == "properties" else 3
    return ".".join(parts[: min(depth, len(parts) - 1)])


def _segment(names: tuple[str, ...]) -> str:
    if set(names) <= set(_SURFACES):
        names = tuple(name for name in _SURFACES if name in names)
    if set(names) == set(_SURFACES):
        return "<surface>"
    if set(names) == set(IRRIGATION_WEEKDAYS):
        return "<weekday>"
    return names[0] if len(names) == 1 else f"{{{','.join(names)}}}"


def _merged(paths: Iterable[str]) -> list[tuple[tuple[str, ...], ...]]:
    """Join paths that differ in one segment, until no two do."""
    shapes = [tuple((part,) for part in path.split(".")) for path in paths]
    position = 0
    while shapes and position < len(shapes[0]):
        joined: dict[tuple, list[str]] = {}
        for shape in shapes:
            others = (shape[:position], shape[position + 1 :])
            joined.setdefault(others, []).extend(shape[position])
        shapes = [
            (*before, tuple(names), *after) for (before, after), names in joined.items()
        ]
        position += 1
    return shapes


def table_rows(
    fields: Iterable[FieldCoverage],
    cells: Callable[[FieldCoverage], tuple[str, ...]],
) -> list[TableRow]:
    """Return one row for every set of fields that share a name and all *cells*.

    Only the blocks that hold the fields may differ, so ``alb`` of seven
    surfaces is one row and two settings with different names never are.
    """
    groups: dict[tuple, list[str]] = {}
    for field in fields:
        name = field.path.rpartition(".")[2]
        family = next((names for names in _TOGETHER if name in names), name)
        depth = field.path.count(".")
        key = (_section_of(field.path), depth, family, cells(field))
        groups.setdefault(key, []).append(field.path)
    rows: list[TableRow] = []
    for (*_, shared), paths in groups.items():
        for shape in _merged(paths):
            members = [""]
            for names in shape:
                members = [f"{m}.{name}" for m in members for name in names]
            rows.append(
                TableRow(
                    paths=tuple(member[1:] for member in members),
                    pattern=".".join(map(_segment, shape)),
                    cells=shared,
                )
            )
    order = {path: index for index, path in enumerate(_field_nodes())}
    return sorted(rows, key=lambda row: min(order[path] for path in row.paths))


def _shown(path: str) -> str:
    return path.replace(".*", "[*]")


def _below(path: str, section: str) -> str:
    """Return *path* as a literal, written from *section* down."""
    return f"``{_shown(path.removeprefix(section).lstrip('.'))}``"


def _table(
    caption: str, columns: tuple[tuple[str, int], ...], rows: Iterable[Iterable[str]]
) -> list[str]:
    lines = [
        f".. list-table:: {caption}",
        "   :header-rows: 1",
        f"   :widths: {' '.join(str(width) for _, width in columns)}",
        "   :class: rulebook-table",
        "",
    ]
    for row in ([name for name, _ in columns], *rows):
        for index, cell in enumerate(row):
            lines.append(f"   {'* -' if index == 0 else '  -'} {cell or '-'}")
    return [*lines, ""]


def _heading(title: str, marker: str) -> list[str]:
    return [title, marker * len(title), ""]


def _type_cell(field: FieldCoverage) -> str:
    text = f"{field.type_text}: {field.limits}" if field.limits else field.type_text
    notes = [
        note
        for note, applies in (
            ("internal", field.internal),
            ("worked out", field.worked_out),
        )
        if applies
    ]
    return f"{text} ({', '.join(notes)})" if notes else text


def _physics_sample_guide() -> list[str]:
    """Show where the sample sets fields whose table names can be misleading."""
    lai = public_model_physics_key("laimethod")
    snow = public_model_physics_key("snow_use")
    return [
        "In ``sample_config.yml``, look under ``model.physics``. The dots below",
        "show nested YAML mappings. Give each setting in only one place,",
        "even if the values agree.",
        "",
        f"- For ``laimethod``, edit ``{lai}: modelled``.",
        f"- For ``snow_use``, edit ``{snow}: disabled``.",
        "- For ``ohm_inc_qf``, edit ``storage_heat.ohm.include_qf: false``.",
        "- For ``sw_dn_direct_frac`` (marked *internal* in the table), edit",
        "  ``kdown_split_method.constant.sw_dn_direct_frac: 0.45``.",
        "",
        "With ``storage_heat: dyohm_building``, set ``ohm_inc_qf`` directly under",
        "``model.physics``. It applies to the non-building surfaces.",
        "",
    ]


def render_field_coverage_page(
    catalogue: Mapping[str, RuleMetadata], rule_link: Callable[[str], str]
) -> list[str]:
    """Return the lines of the page, below the generated-file header.

    Parameters
    ----------
    catalogue : Mapping of str to RuleMetadata
        The shipped rules by rule ID.
    rule_link : Callable
        Gives the cross-reference to a rule's section from its ID.
    """

    def links(rule_ids: Iterable[str]) -> str:
        return ", ".join(map(rule_link, rule_ids))

    fields = field_coverage(catalogue)
    judged_blocks = block_rules(catalogue)
    unguarded = [field for field in fields if field.unguarded]
    worked_out = [field for field in fields if field.worked_out]
    judges_none = sorted(
        rule_id
        for rule_id, meta in catalogue.items()
        if meta.kind == "check" and not (meta.judges_alone or meta.judges_together)
    )

    def gap_cells(field: FieldCoverage) -> tuple[str, ...]:
        holders = [
            block for block in judged_blocks if field.path.startswith(f"{block}.")
        ]
        rules = dict.fromkeys(
            rule for block in holders for rule in judged_blocks[block]
        )
        return (
            _type_cell(field),
            read_when_text(field.condition, field.path),
            links(rules),
        )

    def field_cells(field: FieldCoverage) -> tuple[str, ...]:
        return (
            _type_cell(field),
            read_when_text(field.condition, field.path),
            links(field.alone),
            links(field.together),
        )

    lines = [
        f".. _{PAGE_LABEL}:",
        "",
        *_heading(PAGE_TITLE, "="),
        f"Every setting of a configuration file ({len(fields)} fields), with the",
        "limits it declares, when the model may read it, and the rules that judge it.",
        "Use it to see which checks a setting has, which settings have none, and",
        "where two rules judge the same one.",
        "",
        "- **Type and limits**: the limits written on the field itself. Where none",
        "  is given, a rule may still refuse a value. *Internal* marks a field the",
        "  model keeps for itself, which a configuration does not normally set.",
        "  *Worked out* marks a field whose value can come from elsewhere: the",
        "  table below says how.",
        "- **Read when**: the options and site data under which the model may read",
        "  the field. *Own* stands for the surface the field belongs to.",
        "- **Judged alone**: rules whose finding rests on the field's own value,",
        "  or on whether it is given at all.",
        "- **Judged with others**: rules that compare the field with other fields",
        "  or other sites.",
        "- ``<surface>`` stands for the seven land covers, ``<weekday>`` for the",
        "  seven days, and ``{a,b}`` for each name listed.",
        "",
        "Rules that only use a field, such as a switch that decides whether the rule",
        "applies, are not listed against it. A rule that judges a whole block is",
        "named above the table of that block, not against each field in it.",
        "",
        "These rules judge no single field: " + links(judges_none) + ".",
        f"Of these, {links(('schema_completeness', 'pydantic_model'))} cover every",
        "field: whether it is known, given where it must be, and of the right type.",
        "",
        *_heading("Fields whose value can be worked out", "-"),
        f"SUEWS can find the value of these {len(worked_out)} fields itself: from other",
        "fields, from the forcing data, or from what it falls back on when a run",
        "starts or its output is saved. The table says when it does so. A field that",
        "is not in this table may still have an ordinary default, which the",
        ":doc:`YAML Configuration Reference <../config-reference/index>` gives.",
        "",
        *_table(
            "Fields whose value can be worked out",
            (("Field", 40), ("How it is worked out", 60)),
            (
                (f"``{_shown(row.pattern)}``", *row.cells)
                for row in table_rows(worked_out, lambda field: (field.worked_out,))
            ),
        ),
        "The table is not a list of everything the model computes. Under some options",
        "it uses a value of its own in place of one the file gives, such as the",
        "roughness length, or the initial roof and wall temperatures with the",
        "implicit EHC scheme. Corrections that ``suews validate`` proposes are",
        "described with the rule that proposes them.",
        "",
        *_heading("Fields with neither a limit nor a rule", "-"),
        f"The model may read these {len(unguarded)} fields, and no limit or rule of",
        "their own applies: only their type is checked and, for some, that the",
        "number is finite.",
        "",
    ]
    text = [field for field in unguarded if field.type_text == "text"]
    internal = [field for field in unguarded if field.internal]
    written = [field for field in unguarded if field not in text + internal]
    lines += _table(
        "Fields a configuration sets with neither a limit nor a rule",
        (
            ("Field", 40),
            ("Type", 14),
            ("Read when", 26),
            ("Rules on the block that holds it", 20),
        ),
        (
            (f"``{_shown(row.pattern)}``", *row.cells)
            for row in table_rows(written, gap_cells)
        ),
    )
    for reason, members in (
        ("hold free text, which has no range to check", text),
        ("are kept by the model for itself", internal),
    ):
        names = [
            f"``{_shown(row.pattern)}``" for row in table_rows(members, lambda _: ())
        ]
        lines += [f"Another {len(members)} {reason}: {', '.join(names)}.", ""]
    sections: dict[str, list[FieldCoverage]] = {}
    for field in fields:
        sections.setdefault(_section_of(field.path), []).append(field)
    for section, members in sections.items():
        title = f"Fields of ``{_shown(section)}``" if section else "Top-level fields"
        lines += _heading(title, "-")
        below: dict[tuple[str, tuple[str, ...]], list[str]] = {}
        for block, rules in judged_blocks.items():
            if block == section:
                lines += [f"Rules on the block itself: {links(rules)}.", ""]
            elif _section_of(f"{block}.") == section:
                below.setdefault((block.rpartition(".")[2], rules), []).append(block)
        for (_, rules), blocks in below.items():
            for shape in _merged(blocks):
                shown = _below(".".join(map(_segment, shape)), section)
                lines += [f"Rules on {shown}: {links(rules)}.", ""]
        if section == "model.physics":
            lines += _physics_sample_guide()
        lines += _table(
            f"{title.replace('``', '')} ({len(members)} fields)",
            (
                ("Field", 24),
                ("Type and limits", 16),
                ("Read when", 22),
                ("Judged alone", 19),
                ("Judged with others", 19),
            ),
            (
                (_below(row.pattern, section), *row.cells)
                for row in table_rows(members, field_cells)
            ),
        )
    return lines
