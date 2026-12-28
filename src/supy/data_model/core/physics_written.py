"""The one written form of each physics option (gh#2890, gh#2913).

A configuration file names its physics options. This module holds the written
form of each option code, rewrites a ``model.physics`` block to those forms,
and finds the numeric codes the loader no longer reads. The registries in
``physics_families`` and ``physics_orthogonal`` say which other spellings are
read; integer codes stay the internal representation.
"""

from __future__ import annotations

from collections.abc import Iterable, Mapping
import math
from numbers import Integral, Real
from typing import Any

import yaml

from .field_errors import InvalidFieldValue
from .physics_families import (
    _PHYSICS_NAME_SPECS,
    MODEL_PHYSICS_ENUM_FIELDS,
    PHYSICS_FAMILIES,
    PHYSICS_PUBLIC_KEY_ALIASES,
    REFUSED_CODES,
    STEBBS_PHYSICS_ENUM_FIELDS,
    STEBBS_PUBLIC_KEY_ALIASES,
    UNNAMED_CODES,
    coerce_nested_to_flat,
    public_model_physics_key,
)
from .physics_orthogonal import (
    _EMISSIONS_ANTHROPOGENIC_OFFSETS,
    _EMISSIONS_BIOGENIC_OFFSETS,
    _EMISSIONS_HEAT_CODES,
    _NARP_CODES,
    _SPARTACUS_CODES,
    _STORAGE_HEAT_QF_KEYS,
    _unwrap_enum_scalar,
    coerce_orthogonal_to_flat,
    fold_kdown_split_constant_direct_fraction,
    fold_storage_heat_ohm_inc_qf,
)
from .type import resolve_stebbs_method_code

_UNKNOWN_NAME = "scheme.unknown_name"

_FRACTION = "sw_dn_direct_frac"

# Written names that differ from the registry's canonical name: the citation
# tags the published sample configuration uses.
_CITATION_NAMES: dict[str, dict[int, str]] = {
    "roughness_length_heat": {1: "B82", 2: "K09", 3: "VG00", 4: "K07"},
    "roughness_sublayer": {1: "HF08"},
    "stability": {3: "CN98", 4: "BH71"},
    "surface_conductance": {1: "J11", 2: "W16"},
}

# Options whose off or on state YAML reads as a boolean when it is not quoted.
_BOOLEAN_STATES: dict[str, tuple[bool, ...]] = {
    "snow_use": (False, True),
    "same_albedo_wall": (False, True),
    "same_albedo_roof": (False, True),
    "same_emissivity_wall": (False, True),
    "same_emissivity_roof": (False, True),
    "control_ehc_stability": (False,),
}

# The legacy reader accepts these booleans only when STEBBS is active.
# A single option, including one in a partial update, lacks that context.
_NO_BOOLEAN = frozenset({"capacitance", "setpoint"})


def _net_radiation_forms() -> dict[int, Any]:
    forms: dict[int, Any] = {0: "observed"}
    for (ldown, variant), code in _NARP_CODES.items():
        options = {"ldown": ldown}
        if variant != "standard":
            options["variant"] = variant
        forms[code] = {"narp": options}
    for ldown, code in _SPARTACUS_CODES.items():
        forms[code] = {"spartacus": {"ldown": ldown}}
    return forms


def _emissions_forms() -> dict[int, Any]:
    forms: dict[int, Any] = {0: "observed", 7: "stebbs"}
    detailed = _EMISSIONS_ANTHROPOGENIC_OFFSETS["detailed"]
    for heat, code in _EMISSIONS_HEAT_CODES.items():
        name = heat.upper()
        forms[code] = {"heat": name}
        forms[code + detailed] = {"heat": name, "co2": {"anthropogenic": "detailed"}}
        for biogenic, offset in _EMISSIONS_BIOGENIC_OFFSETS.items():
            if biogenic == "none":
                continue
            for anthropogenic in ("qf_linked", "detailed"):
                step = _EMISSIONS_ANTHROPOGENIC_OFFSETS[anthropogenic]
                forms[offset + code + step] = {
                    "heat": name,
                    "co2": {"anthropogenic": anthropogenic, "biogenic": biogenic},
                }
    return forms


def _build_written_forms() -> dict[str, dict[int, Any]]:
    forms = {
        field: {
            code: _CITATION_NAMES.get(field, {}).get(code, canonical)
            for code, canonical, _ in _PHYSICS_NAME_SPECS[field]
            if code not in UNNAMED_CODES.get(field, ())
        }
        for field in (*MODEL_PHYSICS_ENUM_FIELDS, *STEBBS_PHYSICS_ENUM_FIELDS)
    }
    forms["net_radiation"] = _net_radiation_forms()
    forms["emissions"] = _emissions_forms()
    return forms


WRITTEN_FORMS: dict[str, dict[int, Any]] = _build_written_forms()


def readable_forms(field: str) -> dict[int, Any]:
    """Return the written forms of *field* that a configuration may use."""
    refused = REFUSED_CODES.get(field, ())
    return {
        code: form for code, form in WRITTEN_FORMS[field].items() if code not in refused
    }


def boolean_states(field: str) -> tuple[bool, ...]:
    """Return the boolean switch states accepted for a named physics option."""
    return _BOOLEAN_STATES.get(field, ())


def _settings(form: Any, path: str) -> dict[str, Any]:
    """Return each setting in the nested *form* by its dotted path."""
    if not isinstance(form, Mapping):
        return {}
    found = {}
    for key, value in form.items():
        nested = _settings(value, f"{path}.{key}")
        found.update(nested or {f"{path}.{key}": value})
    return found


def describe_options(field: str, codes: Iterable[int]) -> tuple[str, list[str]]:
    """Return where a file gives the options *codes* of *field*, and their names.

    One setting or one scheme that picks exactly these options stands for them:
    ``emissions.co2.biogenic`` with ``rectangular``, ``net_radiation`` with
    ``spartacus``. Otherwise every option is named.
    """
    wanted = set(codes)
    forms = readable_forms(field)
    for scheme, members in PHYSICS_FAMILIES.get(field, {}).items():
        if members == wanted and all(
            isinstance(forms.get(code), Mapping) and scheme in forms[code]
            for code in members
        ):
            return field, [scheme]
    groups: dict[str, dict[str, set[int]]] = {}
    for code, form in forms.items():
        for path, value in _settings(form, field).items():
            groups.setdefault(path, {}).setdefault(value, set()).add(code)
    for path, members in groups.items():
        names = [name for name, chosen in members.items() if chosen <= wanted]
        if set().union(*(members[name] for name in names)) == wanted:
            return path, names
    return field, [option_text(field, code) for code in sorted(wanted)]


def _copy_form(form: Any) -> Any:
    return (
        {key: _copy_form(value) for key, value in form.items()}
        if isinstance(form, dict)
        else form
    )


def _flow(value: Any) -> str:
    """Write *value* on one line as YAML."""
    text = yaml.safe_dump(value, default_flow_style=True, sort_keys=False, width=1000)
    return text.removesuffix("...\n").strip()


def option_text(field: str, code: int) -> str:
    """Return the written form of an option on one line, as YAML."""
    return _flow(WRITTEN_FORMS[field][code])


def model_physics_setting(field: str, code: int) -> str:
    """Pair the public field path with its YAML value or an unknown code."""
    value = option_text(field, code) if code in WRITTEN_FORMS[field] else str(code)
    return f"model.physics.{public_model_physics_key(field)}: {value}"


def _fields_of(block: Mapping, names, aliases: Mapping[str, str]):
    """Yield ``(field, key)`` for each option *block* gives, by the key it uses."""
    public = {field: key for key, field in aliases.items()}
    for field in names:
        for key in (field, public.get(field)):
            if key is not None and key in block:
                yield field, key


def _option_blocks(document: Any):
    """Yield ``(path, block, fields, aliases)`` for the option blocks present."""
    model = document.get("model") if isinstance(document, Mapping) else None
    physics = model.get("physics") if isinstance(model, Mapping) else None
    if not isinstance(physics, Mapping):
        return
    path = "model.physics"
    yield path, physics, MODEL_PHYSICS_ENUM_FIELDS, PHYSICS_PUBLIC_KEY_ALIASES
    stebbs = physics.get("stebbs")
    if isinstance(stebbs, Mapping):
        yield (
            f"{path}.stebbs", stebbs, STEBBS_PHYSICS_ENUM_FIELDS,
            STEBBS_PUBLIC_KEY_ALIASES,
        )


def _as_code(value: Any) -> int | None:
    """Return the integer *value* stands for, or None when it is not one."""
    value = _unwrap_enum_scalar(value)
    if isinstance(value, Integral):
        return int(value)
    if isinstance(value, Real) and math.isfinite(value) and value == int(value):
        return int(value)
    return None


def _same(first: Any, second: Any) -> bool:
    """Compare two raw values as written: ``0``, ``0.0`` and ``false`` differ."""
    return repr(first) == repr(second)


def _read(field: str, value: Any) -> tuple[int | None, Any]:
    """Read any accepted form of *field*: its code and the ref beside it."""
    try:
        value = coerce_nested_to_flat(field, coerce_orthogonal_to_flat(field, value))
    except (TypeError, ValueError):
        return None, None
    ref = None
    if isinstance(value, Mapping):
        if "value" not in value or not set(value) <= {"value", "ref"}:
            return None, None
        value, ref = value["value"], value.get("ref")
    if isinstance(value, bool) and field in _NO_BOOLEAN:
        return None, None
    return _as_code(value), ref


# -- Rewriting -----------------------------------------------------------------


def _with_ref(form: Any, ref: Any) -> Any:
    form = _copy_form(form)
    if ref is None:
        return form
    if isinstance(form, dict):
        return {**form, "ref": ref}
    return {"value": form, "ref": ref}


def _without_defaults(value: Any) -> Any:
    """Drop the axes that say nothing, to compare an authored form."""
    if not isinstance(value, Mapping):
        return value
    kept = {
        key: _without_defaults(item)
        for key, item in value.items()
        if (key, item) != ("variant", "standard")
        and not (key in {"anthropogenic", "biogenic"} and item == "none")
    }
    if kept.get("co2") == {}:
        del kept["co2"]
    return kept


def _has_two_refs(value: Any) -> bool:
    """Say whether an option carries a ``ref`` both beside and inside its form."""
    return (
        isinstance(value, Mapping)
        and value.get("ref") is not None
        and any(
            isinstance(inner, Mapping) and inner.get("ref") is not None
            for key, inner in value.items()
            if key != "ref"
        )
    )


def _keeps_two_refs(field: str, value: Any) -> bool:
    """Say whether an option with two refs has no code, and so stays as it is."""
    return (
        _has_two_refs(value)
        and _written_number(field, value)[1] is None
        and not any(_qf_codes(field, value))
    )


def respell_option(field: str, value: Any) -> Any:
    """Return *value* in the written form of *field*.

    An authored written form is returned as it is, and so is a value that
    names no option: the loader or the model check reports it. A named option
    with two refs also stays, because the written form holds one.
    """
    if _keeps_two_refs(field, value):
        return value
    code, ref = _read(field, value)
    form = WRITTEN_FORMS[field].get(code)
    if form is None:
        return value
    written = _with_ref(form, ref)
    return value if _same(_without_defaults(value), written) else written


def _respell_storage_heat(physics: dict) -> None:
    """Write the storage heat option, with ``include_qf`` under ``ohm``."""
    if _keeps_two_refs("storage_heat", physics.get("storage_heat")):
        if "ohm_inc_qf" in physics:
            physics["ohm_inc_qf"] = respell_option("ohm_inc_qf", physics["ohm_inc_qf"])
        return
    flat = dict(physics)
    try:
        fold_storage_heat_ohm_inc_qf(flat, "ModelPhysics", legacy_nested=False)
    except (TypeError, ValueError):
        return
    code, ref = _read("storage_heat", flat.get("storage_heat"))
    qf_code, qf_ref = _read("ohm_inc_qf", flat.get("ohm_inc_qf"))
    names_ohm = WRITTEN_FORMS["storage_heat"].get(code) == "ohm"
    if names_ohm and qf_code in {0, 1} and qf_ref is None:
        written = _with_ref({"ohm": {"include_qf": bool(qf_code)}}, ref)
        physics["storage_heat"] = written
        physics.pop("ohm_inc_qf", None)
        return
    for field in ("storage_heat", "ohm_inc_qf"):
        if field in physics:
            physics[field] = respell_option(field, physics[field])


def _respell_kdown_split(physics: dict) -> None:
    """Write the shortwave split option, with its fraction under ``constant``."""
    flat = dict(physics)
    try:
        fold_kdown_split_constant_direct_fraction(flat, "ModelPhysics")
    except (TypeError, ValueError):
        return
    code, ref = _read("kdown_split_method", flat.get("kdown_split_method"))
    names_constant = WRITTEN_FORMS["kdown_split_method"].get(code) == "constant"
    if names_constant and _FRACTION in flat:
        physics["kdown_split_method"] = _with_ref(
            {"constant": {_FRACTION: flat[_FRACTION]}}, ref
        )
        physics.pop(_FRACTION, None)
    elif "kdown_split_method" in physics:
        physics["kdown_split_method"] = respell_option(
            "kdown_split_method", physics["kdown_split_method"]
        )


def respell_options(document: Any) -> list[str]:
    """Rewrite the physics options of *document* to their written forms.

    Edits the mappings of *document* in place and returns the path of every
    option it rewrote. Values that name no option are left alone.
    """
    changed = []
    for path, block, fields, aliases in _option_blocks(document):
        before = dict(block)
        if "storage_heat" in fields:
            _respell_storage_heat(block)
            _respell_kdown_split(block)
        for field, key in list(_fields_of(block, fields, aliases)):
            if field not in {"storage_heat", "ohm_inc_qf", "kdown_split_method"}:
                block[key] = respell_option(field, block[key])
        changed += [
            f"{path}.{key}"
            for key, value in before.items()
            if key not in block or not _same(block[key], value)
        ]
    return changed


# -- Finding boolean choices and numeric codes ---------------------------------


def _written_number(field: str, value: Any) -> tuple[str, Any]:
    """Return the family suffix and the raw number or non-switch boolean."""
    place = ""
    if isinstance(value, Mapping):
        if field == "emissions" and isinstance(value.get("heat"), Mapping):
            heat = value["heat"].get("value")
            if isinstance(heat, bool):
                return ".heat", heat
        family = next(
            (key for key in PHYSICS_FAMILIES.get(field, ())
             if isinstance(value.get(key), Mapping) and "value" in value[key]),
            None,
        )
        if family is not None:
            place, value = f".{family}", value[family]
        value = value.get("value")
    if isinstance(value, bool):
        return place, None if value in _BOOLEAN_STATES.get(field, ()) else value
    return place, value if isinstance(value, Real) else None


def boolean_alternatives(field: str) -> str:
    """List the written choices without expanding every combination of axes."""
    if field == "control_ehc_stability":
        return "Here false means off. The methods are " + " and ".join(
            name for code, name in readable_forms(field).items() if code
        )
    forms = readable_forms(field).values()
    # Show the heat choices without optional CO2 settings, and the radiation
    # families without the optional NARP variants.
    return "Allowed forms are " + ", ".join(
        _flow(form)
        for form in forms
        if not isinstance(form, dict)
        or ("co2" not in form and "variant" not in form.get("narp", {}))
    )


def _boolean_options(document: Any):
    """Yield the option path, authored leaf, field, flag and original entry."""
    for path, block, fields, aliases in _option_blocks(document):
        for field, key in _fields_of(block, fields, aliases):
            entry = block[key]
            place, flag = _written_number(field, entry)
            if isinstance(flag, bool):
                option = f"{path}.{key}"
                leaf = option + place + (".value" if isinstance(entry, Mapping) else "")
                yield option, leaf, field, flag, entry


class BooleanOptionError(ValueError):
    """Carry each rejected choice separately into the validation report."""

    def __init__(self, errors: dict[str, InvalidFieldValue]) -> None:
        self.errors = errors
        super().__init__("\n".join(f"{error.path}: {error}" for error in errors.values()))


def find_boolean_options(document: Any) -> dict[str, InvalidFieldValue]:
    """Check the raw options before migration or model construction (gh#3094).

    What the rule says: A boolean can turn a switch on or off. It cannot
    choose a method by its number.

    When it applies: Check physics options supplied in schema ``2026.6.dev33``
    or later, even when the method is inactive. Loading and validation use
    the file's schema. A partial update uses its own label and only the
    options it supplies. In both cases an unlabelled input counts as current.
    Conversion uses the source schema it resolves, including ``--from``.

    The catalogue sees the converted document, after a boolean could already
    have become a method name.
    """
    return {
        option: InvalidFieldValue(
            leaf,
            f"{option.rsplit('.', 1)[-1]} cannot be a boolean here (got {_shown(flag)}). "
            f"{boolean_alternatives(field)}.",
            code=_UNKNOWN_NAME,
        )
        for option, leaf, field, flag, _ in _boolean_options(document)
    }


def refuse_boolean_options(document: Any) -> None:
    """Refuse every ambiguous method before it could be converted to a name."""
    errors = find_boolean_options(document)
    if errors:
        raise BooleanOptionError(errors)


def legacy_boolean_choices(document: Any) -> dict[str, str]:
    """Describe only choices the old reader can actually resolve by name."""
    choices = {}
    for option, leaf, field, flag, entry in _boolean_options(document):
        code, _ = _read(field, entry)
        if code in readable_forms(field):
            choices[option] = f"{leaf}: {_shown(flag)} became {option_text(field, code)}"
    return choices


def name_legacy_stebbs_options(physics: dict) -> list[str]:
    """Name boolean methods accepted by active STEBBS and return their notices."""
    stebbs = physics.get("stebbs")
    if not isinstance(stebbs, dict) or resolve_stebbs_method_code(physics) not in {1, 2}:
        return []
    notices = []
    for field in sorted(_NO_BOOLEAN):
        entry = stebbs.get(field)
        flag = entry.get("value") if isinstance(entry, dict) else entry
        if not isinstance(flag, bool):
            continue
        path = f"model.physics.stebbs.{field}"
        name = WRITTEN_FORMS[field][int(flag)]
        if isinstance(entry, dict):
            if not entry.keys() <= {"value", "ref"}:
                continue
            path += ".value"
            entry["value"] = name
        else:
            stebbs[field] = name
        notices.append(f"{path}: {_shown(flag)} became {name}")
    return notices


def _qf_codes(field: str, entry: Any):
    """Yield ``(key, number, code)`` for each ``include_qf`` given as a code."""
    ohm = entry.get("ohm") if isinstance(entry, Mapping) else None
    if field != "storage_heat" or not isinstance(ohm, Mapping):
        return
    for qf_key in _STORAGE_HEAT_QF_KEYS:
        number = ohm.get(qf_key)
        if isinstance(number, Mapping):
            number = number.get("value")
        # The reader of this option also takes a quoted code.
        if isinstance(number, str) and number.strip() in {"0", "1"}:
            number = int(number)
        code = _as_code(number)
        if code in {0, 1} and not isinstance(number, bool):
            yield qf_key, number, code


def _shown(number: Any) -> str:
    return str(number).lower() if isinstance(number, bool) else str(number)


def _numeric_codes(document: Any):
    """Yield ``(path, key, number, form)`` for each option given as a code.

    Only codes that have a written form the model accepts count. The model
    check reports a reserved code, the code of a method no longer available,
    a number that was never a code and a code under the wrong family tag.
    """
    for path, block, fields, aliases in _option_blocks(document):
        for field, key in _fields_of(block, fields, aliases):
            entry = block[key]
            place, number = _written_number(field, entry)
            code = None if isinstance(number, bool) else _as_code(number)
            form = readable_forms(field).get(code)
            family = PHYSICS_FAMILIES.get(field, {}).get(place.removeprefix("."))
            if form is not None and (family is None or code in family):
                yield f"{path}.{key}{place}", key, number, form
            for qf_key, number, code in _qf_codes(field, entry):
                yield f"{path}.{key}.ohm.{qf_key}", "include_qf", number, code == 1


def _convert_command(document: Any) -> str:
    """Return the command that rewrites *document*; it needs a schema version."""
    if isinstance(document, Mapping) and document.get("schema_version"):
        return "`suews convert`"
    return "`suews convert --from VERSION` (the file has no schema_version)"


def find_numeric_option_codes(document: Any) -> list[InvalidFieldValue]:
    """List every physics option of *document* given as a numeric code."""
    command = _convert_command(document)
    return [
        InvalidFieldValue(
            path,
            f"{key!r} is given as {_shown(number)}; option codes are no longer read. "
            f"Write the option by name, `{key}: {_flow(form)}`, or run "
            f"{command} on the file to rewrite every code.",
            code=_UNKNOWN_NAME,
        )
        for path, key, number, form in _numeric_codes(document)
    ]


def reserved_option_codes(document: Any) -> list[str]:
    """Describe each reserved code of *document*, which has no written form."""
    return [
        f"{path}.{key} is the reserved code {code}, which has no method behind it "
        "and so no name to convert to; write one of: "
        f"{', '.join(WRITTEN_FORMS[field].values())}"
        for path, block, fields, aliases in _option_blocks(document)
        for field, key in _fields_of(block, fields, aliases)
        if (code := _read(field, block[key])[0]) in UNNAMED_CODES.get(field, ())
    ]


def surplus_option_refs(document: Any) -> list[str]:
    """Describe each option code of *document* that carries two refs.

    The written form holds one, so the rewrite keeps the inner one.
    """
    return [
        f"{path}.{key} has a ref beside the option and another inside it; "
        f"the one beside it is not kept: {block[key]['ref']!r}"
        for path, block, fields, aliases in _option_blocks(document)
        for field, key in _fields_of(block, fields, aliases)
        if _has_two_refs(block[key]) and not _keeps_two_refs(field, block[key])
    ]


def refuse_numeric_option_codes(document: Any, *, is_patch: bool = False) -> None:
    """Raise one error that names every numeric option code of *document*.

    A patch passed to ``update_config`` is no file, so its message does not
    send the user to the converter.
    """
    found = list(_numeric_codes(document))
    if not found:
        return
    lines = [
        f"  {path}: {_shown(number)} -> `{key}: {_flow(form)}`"
        for path, key, number, form in found
    ]
    remedy = (
        ""
        if is_patch
        else f", or run {_convert_command(document)} on the file to rewrite every code"
    )
    raise InvalidFieldValue(
        found[0][0],
        "Option codes are no longer read. Write each option by name as shown"
        f"{remedy}:\n"
        + "\n".join(lines),
        code=_UNKNOWN_NAME,
    )
