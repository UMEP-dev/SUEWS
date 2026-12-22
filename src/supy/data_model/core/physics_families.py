"""Readable and family-tagged physics option registry (gh#972 follow-up).

The canonical internal representation of a ``model.physics`` option is flat
(``{value: N}``). Python code may still build a model from codes, with or
without a family tag, which is checked against the codes it covers and then
discarded::

    net_radiation:
      spartacus:
        value: 1001

A configuration file names its options instead: the loader refuses numeric
codes, and saved files carry the written forms (``physics_written``,
gh#2913). Files may use any registered human-readable method name::

    storage_heat: ohm
    stability: cn98
    stebbs:
      capacitance: provided

This registry describes the current schema. The YAML converter upgrades
retired method names before older configurations reach this reader.
"""

from __future__ import annotations

from collections.abc import Mapping
from enum import Enum
from numbers import Integral, Real
import re
from typing import Any

from .field_errors import InvalidFieldValue
from .field_names import (
    bridge_columns,
    bridge_renames,
    public_aliases,
    raw_reader_renames,
    raw_reader_reverse_names,
    spellings_of,
)
from .physics_orthogonal import (
    SpellingClashError,
    check_storage_heat_qf_paths,
    coerce_orthogonal_to_flat,
    fold_kdown_split_constant_direct_fraction,
    fold_storage_heat_ohm_inc_qf,
)

PHYSICS_FAMILIES: dict[str, dict[str, frozenset[int]]] = {
    "net_radiation": {
        "forcing": frozenset({0}),
        "narp": frozenset({1, 2, 3, 11, 12, 13, 100, 200, 300}),
        "spartacus": frozenset({1001, 1002, 1003}),
    },
    "storage_heat": {
        "observed": frozenset({0}),
        "ohm": frozenset({1}),
        "anohm": frozenset({3}),
        "estm": frozenset({4}),
        "ehc": frozenset({5}),
        "dyohm": frozenset({6}),
        "stebbs": frozenset({7}),
        "dyohm_building": frozenset({8}),
    },
    "emissions": {
        "observed": frozenset({0}),
        "simple": frozenset({1, 2, 3, 4, 5, 6}),
        "stebbs": frozenset({7}),
        "biogenic_rectangular": frozenset({11, 12, 13, 14, 15, 16}),
        "biogenic_bellucco_local": frozenset({21, 22, 23, 24, 25, 26}),
        "biogenic_bellucco_general": frozenset({31, 32, 33, 34, 35, 36}),
        "biogenic_conductance": frozenset({41, 42, 43, 44, 45, 46}),
    },
}

# Public sample/config surface names that fold to long-standing internal
# ModelPhysics / StebbsPhysics fields without changing Fortran state columns.
# Derived directly from the field-name ledger (#2690).
PHYSICS_PUBLIC_KEY_ALIASES: dict[str, str] = public_aliases(
    "ModelPhysics", own_only=True
)
STEBBS_PUBLIC_KEY_ALIASES: dict[str, str] = public_aliases(
    "StebbsPhysics", own_only=True
)

_PHYSICS_NAME_SPECS: dict[str, list[tuple[int, str, tuple[str, ...]]]] = {
    "net_radiation": [
        (0, "observed", ("forcing",)),
        (1, "ldown_observed", ()),
        (2, "ldown_cloud", ()),
        (3, "ldown_air", ()),
        (11, "ldown_surface", ()),
        (12, "ldown_cloud_surface", ()),
        (13, "ldown_air_surface", ()),
        (100, "ldown_zenith", ()),
        (200, "ldown_cloud_zenith", ()),
        (300, "ldown_air_zenith", ()),
        (1001, "ldown_ss_observed", ()),
        (1002, "ldown_ss_cloud", ()),
        (1003, "ldown_ss_air", ()),
    ],
    "kdown_split_method": [
        (1, "forcing", ()),
        (2, "constant", ()),
        (3, "perez", ()),
        (4, "reindl", ()),
    ],
    "emissions": [
        (0, "observed", ()),
        (1, "l11", ()),
        (2, "j11", ()),
        (3, "l11_updated", ()),
        (4, "j19", ()),
        (5, "j19_updated", ()),
        (6, "l11_updated_detailed", ()),
        (7, "stebbs", ()),
        (11, "biogen_rect_l11", ()),
        (12, "biogen_rect_j11", ()),
        (13, "biogen_rect_l11_updated", ()),
        (14, "biogen_rect_l11_detailed", ()),
        (15, "biogen_rect_j11_detailed", ()),
        (16, "biogen_rect_l11_updated_detailed", ()),
        (21, "biogen_bellucco_local_l11", ()),
        (22, "biogen_bellucco_local_j11", ()),
        (23, "biogen_bellucco_local_l11_updated", ()),
        (24, "biogen_bellucco_local_l11_detailed", ()),
        (25, "biogen_bellucco_local_j11_detailed", ()),
        (26, "biogen_bellucco_local_l11_updated_detailed", ()),
        (31, "biogen_bellucco_general_l11", ()),
        (32, "biogen_bellucco_general_j11", ()),
        (33, "biogen_bellucco_general_l11_updated", ()),
        (34, "biogen_bellucco_general_l11_detailed", ()),
        (35, "biogen_bellucco_general_j11_detailed", ()),
        (36, "biogen_bellucco_general_l11_updated_detailed", ()),
        (41, "biogen_conductance_l11", ()),
        (42, "biogen_conductance_j11", ()),
        (43, "biogen_conductance_l11_updated", ()),
        (44, "biogen_conductance_l11_detailed", ()),
        (45, "biogen_conductance_j11_detailed", ()),
        (46, "biogen_conductance_l11_updated_detailed", ()),
    ],
    "storage_heat": [
        (0, "observed", ()),
        (1, "ohm", ("ohm_without_qf",)),
        (3, "anohm", ("s17",)),
        (4, "estm", ("o05",)),
        (5, "ehc", ()),
        (6, "dyohm", ("l25",)),
        (7, "stebbs", ()),
        (8, "dyohm_building", ("dyohm_buildings", "dyohm_bldg", "dyohm_bldgs")),
    ],
    "ohm_inc_qf": [(0, "exclude", ()), (1, "include", ())],
    "roughness_length_momentum": [
        (1, "fixed", ()),
        (2, "variable", ()),
        (3, "macdonald", ("m98",)),
        (4, "lambdap_dependent", ("go99",)),
        (5, "alternative", ()),
    ],
    "roughness_length_heat": [
        (1, "brutsaert", ("b82",)),
        (2, "kawai", ("k09",)),
        (3, "voogt_grimmond", ("vg00",)),
        (4, "kanda", ("k07",)),
        (5, "adaptive", ()),
    ],
    "stability": [
        (0, "not_used", ()),
        (1, "not_used2", ()),
        (2, "hoegstrom", ()),
        (3, "campbell_norman", ("cn98",)),
        (4, "businger_hoegstrom", ("bh71",)),
    ],
    "soil_moisture": [
        (0, "modelled", ()),
        (1, "observed", ()),
    ],
    "water_use": [(0, "modelled", ()), (1, "observed", ())],
    "laimethod": [(0, "observed", ()), (1, "modelled", ())],
    "roughness_sublayer": [
        (0, "most", ()),
        (1, "hf08", ()),
        (2, "variable", ()),
    ],
    "frontal_area_index": [
        # Source-of-input selector on the shared observed/modelled axis
        # (matches laimethod, water_use, soil_moisture). Code 0 takes
        # the site-supplied FAI ("observed"); code 1 derives it internally.
        (0, "observed", ()),
        (1, "modelled", ()),
    ],
    "roughness_sublayer_level": [
        (0, "none", ()),
        (1, "basic", ()),
        (2, "detailed", ()),
    ],
    "surface_conductance": [
        (1, "jarvi", ("j11",)),
        (2, "ward", ("w16",)),
    ],
    "snow_use": [(0, "disabled", ()), (1, "enabled", ())],
    # Legacy flat STEBBS master toggle; the current public surface is the
    # nested `stebbs.enabled` boolean (gh#2694 retired `stebbs.parameters`).
    "stebbs": [(0, "none", ()), (1, "default", ()), (2, "provided", ())],
    # Reading/STEBBS Column-D public selector name: `capacitance`, not
    # `capacitance_method` (Silvia Rognone mapping_names_28May.xlsx, row 115).
    "capacitance": [
        (0, "default", ()),
        (1, "provided", ()),
        (2, "parameterise", ("parameterize",)),
    ],
    "setpoint": [
        (0, "constant", ()),
        (1, "dependent", ()),
        (2, "scheduled", ()),
    ],
    "ehc_surface_coupling": [(0, "explicit", ()), (1, "implicit", ())],
    "control_ehc_stability": [(0, "off", ()), (1, "relax", ()), (2, "secant", ())],
    "same_albedo_wall": [(0, "disabled", ()), (1, "enabled", ())],
    "same_albedo_roof": [(0, "disabled", ()), (1, "enabled", ())],
    "same_emissivity_wall": [(0, "disabled", ()), (1, "enabled", ())],
    "same_emissivity_roof": [(0, "disabled", ()), (1, "enabled", ())],
}

# Codes that exist but have no method behind them, so no name to write.
UNNAMED_CODES: dict[str, frozenset[int]] = {
    "stability": frozenset({0, 1}),
    "roughness_length_momentum": frozenset({5}),
}

# Named methods the model refuses (AnOHM, ESTM), with the methods to use instead.
REFUSED_CODES: dict[str, tuple[int, ...]] = {"storage_heat": (3, 4)}

MODEL_PHYSICS_ENUM_FIELDS: tuple[str, ...] = (
    "net_radiation",
    "kdown_split_method",
    "emissions",
    "storage_heat",
    "ohm_inc_qf",
    "ehc_surface_coupling",
    "control_ehc_stability",
    "roughness_length_momentum",
    "roughness_length_heat",
    "stability",
    "soil_moisture",
    "water_use",
    "laimethod",
    "roughness_sublayer",
    "frontal_area_index",
    "roughness_sublayer_level",
    "surface_conductance",
    "snow_use",
)

STEBBS_PHYSICS_ENUM_FIELDS: tuple[str, ...] = (
    "capacitance",
    "setpoint",
    "same_albedo_wall",
    "same_albedo_roof",
    "same_emissivity_wall",
    "same_emissivity_roof",
)

PHYSICS_ENUM_FIELDS: tuple[str, ...] = tuple(_PHYSICS_NAME_SPECS)


def _build_lookup_tables() -> tuple[
    dict[str, dict[int, str]], dict[str, dict[str, int]]
]:
    code_to_canonical: dict[str, dict[int, str]] = {}
    alias_to_code: dict[str, dict[str, int]] = {}
    for field_name, specs in _PHYSICS_NAME_SPECS.items():
        canon: dict[int, str] = {}
        aliases: dict[str, int] = {}
        for code, canonical, extras in specs:
            canon[code] = canonical
            for name in (canonical, *extras):
                key = name.lower()
                if key in aliases and aliases[key] != code:
                    raise ValueError(
                        f"physics_families: alias {key!r} for '{field_name}' "
                        f"maps to both {aliases[key]} and {code}."
                    )
                aliases[key] = code
        code_to_canonical[field_name] = canon
        alias_to_code[field_name] = aliases
    return code_to_canonical, alias_to_code


_CODE_TO_CANONICAL, _ALIAS_TO_CODE = _build_lookup_tables()
_CITATION_ALIAS_RE = re.compile(r"^[a-z]{1,3}\d{2}$")
_CITATION_PREFERRED_FIELDS = frozenset(
    {
        "emissions",
        "roughness_length_momentum",
        "roughness_length_heat",
        "stability",
        "surface_conductance",
    }
)
_COMPATIBILITY_DISPLAY_NAMES = {
    ("roughness_sublayer", 0): "MOST",
    ("roughness_sublayer", 1): "HF08",
}

_PHYSICS_CANONICAL_TO_PUBLIC = {
    canonical_name: public_name
    for public_name, canonical_name in PHYSICS_PUBLIC_KEY_ALIASES.items()
}
_STEBBS_CANONICAL_TO_PUBLIC = {
    canonical_name: public_name
    for public_name, canonical_name in STEBBS_PUBLIC_KEY_ALIASES.items()
}


def accepted_physics_names(field_name: str) -> tuple[str, ...]:
    """Return registered readable names accepted for one physics selector."""
    return tuple(sorted(_ALIAS_TO_CODE.get(field_name, ())))


def canonical_physics_name(field_name: str, code: int) -> str | None:
    """Return the canonical readable name for a physics selector code."""
    return _CODE_TO_CANONICAL.get(field_name, {}).get(int(code))


def preferred_physics_name(field_name: str, code: int) -> str | None:
    """Return the preferred public readable name for a physics selector code."""
    code_int = int(code)
    if (field_name, code_int) in _COMPATIBILITY_DISPLAY_NAMES:
        return _COMPATIBILITY_DISPLAY_NAMES[(field_name, code_int)]
    if field_name in _CITATION_PREFERRED_FIELDS:
        table = _ALIAS_TO_CODE.get(field_name, {})
        for name, alias_code in table.items():
            if alias_code == code_int and _CITATION_ALIAS_RE.match(name):
                return name.upper()
    return canonical_physics_name(field_name, code_int)


def public_model_physics_key(field_name: str) -> str:
    """Return the preferred public key for a top-level ModelPhysics field."""
    return _PHYSICS_CANONICAL_TO_PUBLIC.get(field_name, field_name)


def public_stebbs_physics_key(field_name: str) -> str:
    """Return the preferred public key for a nested STEBBS physics field."""
    return _STEBBS_CANONICAL_TO_PUBLIC.get(field_name, field_name)


def _alias_clashes(
    values: Mapping, aliases: Mapping[str, str], class_name: str
) -> list[SpellingClashError]:
    return [
        SpellingClashError(class_name, public_name, canonical_name)
        for public_name, canonical_name in aliases.items()
        if public_name in values and canonical_name in values
    ]


def _fold_aliases(values: dict, aliases: Mapping[str, str], class_name: str) -> dict:
    clashes = _alias_clashes(values, aliases, class_name)
    if clashes:
        raise clashes[0]
    for public_name, canonical_name in aliases.items():
        if public_name in values:
            values[canonical_name] = values.pop(public_name)
    return values


def fold_public_physics_key_aliases(values: dict, class_name: str) -> dict:
    """Fold public-facing physics key aliases to canonical internal fields."""
    return _fold_aliases(values, PHYSICS_PUBLIC_KEY_ALIASES, class_name)


def fold_stebbs_public_key_aliases(values: dict, class_name: str) -> dict:
    """Fold public-facing nested STEBBS aliases to canonical internal leaves."""
    return _fold_aliases(values, STEBBS_PUBLIC_KEY_ALIASES, class_name)


def _fold_current_storage_heat_qf(values: dict, class_name: str) -> dict:
    return fold_storage_heat_ohm_inc_qf(values, class_name, legacy_nested=False)


_PHYSICS_SPELLING_FOLDS = (
    fold_public_physics_key_aliases,
    _fold_current_storage_heat_qf,
    fold_kdown_split_constant_direct_fraction,
)
_STEBBS_SPELLING_FOLDS = (fold_stebbs_public_key_aliases,)


def fold_physics_spellings(values: dict, class_name: str) -> dict:
    """Fold every second place a ``model.physics`` value may be written in.

    The loader's one sequence (``ModelPhysics``): public key aliases, then
    ``storage_heat.ohm.include_qf`` (gh#1483) and the constant kdown direct
    fraction to their flat stores. Each fold refuses a value written in two
    places with :class:`SpellingClashError`. Only current forms are read
    here; older spellings are the converter's job.
    """
    for fold in _PHYSICS_SPELLING_FOLDS:
        values = fold(values, class_name)
    return values


def _drop_path(values: dict, dotted: str) -> None:
    """Remove the dotted path *dotted* from *values*, in place, if present."""
    *parents, leaf = dotted.split(".")
    for name in parents:
        values[name] = dict(values[name])
        values = values[name]
    values.pop(leaf, None)


def _block_clashes(block: Mapping, folds, class_name: str) -> list[SpellingClashError]:
    """Run *folds* on a copy of *block*, collecting every clash they refuse.

    After a clash the place it names for removal is dropped from the copy and
    the fold runs again, so every clash in the block is found; any other
    refusal (``ValueError`` or ``TypeError``, as ``flatten_physics_in_config``
    tolerates) ends that fold, the loader reports it, and the next fold runs.
    """
    found: list[SpellingClashError] = []
    # Folds replace top-level entries. _drop_path copies only the edited spine.
    values = dict(block)
    for fold in folds:
        while True:
            try:
                values = fold(values.copy(), class_name)
                break
            except SpellingClashError as clash:
                found.append(clash)
                for removal in clash.removals:
                    _drop_path(values, removal)
            except (TypeError, ValueError):
                break
    return found


def find_spelling_clashes(document: Any) -> list[tuple[str, SpellingClashError]]:
    """Every value of *document* written in two places, with its path.

    Runs the loader's own folds (the sequence of :func:`fold_physics_spellings`
    on ``model.physics``, then the STEBBS alias fold on its nested ``stebbs``
    block) on copies, so a clash is exactly what loading refuses. Each clash
    is named by the full path of the place to remove; the messages are the
    loader's own.
    """
    model = document.get("model") if isinstance(document, Mapping) else None
    physics = model.get("physics") if isinstance(model, Mapping) else None
    if not isinstance(physics, Mapping):
        return []
    # Before conversion the storage heat block can still use legacy leaves.
    entry_folds = (
        check_storage_heat_qf_paths if fold is _fold_current_storage_heat_qf else fold
        for fold in _PHYSICS_SPELLING_FOLDS
    )
    found = [
        (f"model.physics.{clash.remove}", clash)
        for clash in _block_clashes(physics, entry_folds, "ModelPhysics")
    ]
    stebbs = physics.get("stebbs")
    if isinstance(stebbs, Mapping):
        found += [
            (f"model.physics.stebbs.{clash.remove}", clash)
            for clash in _block_clashes(stebbs, _STEBBS_SPELLING_FOLDS, "StebbsPhysics")
        ]
    return found


def drop_spelling_clashes(
    document: dict, clashes: list[tuple[str, SpellingClashError]]
) -> dict:
    """Remove from *document*, in place, the place each clash says to remove.

    *clashes* come from :func:`find_spelling_clashes` on the same document.
    What is left is the document as its author would write it after
    following each clash's message ("Use only ..."): every value is written
    once, so the validator's checks read it as loading would (gh#2671).
    """
    for path, clash in clashes:
        prefix = path.removesuffix(clash.remove)
        for removal in clash.removals:
            _drop_path(document, prefix + removal)
    return document


_STEBBS_PUBLIC_NAMES = {v: k for k, v in STEBBS_PUBLIC_KEY_ALIASES.items()}
_PHYSICS_PUBLIC_NAMES = {v: k for k, v in PHYSICS_PUBLIC_KEY_ALIASES.items()}


def _physics_field_path(field_name: str) -> str:
    """Dotted YAML path of a physics option, as the user writes it.

    Nested STEBBS options sit under ``model.physics.stebbs``, and an option
    folded from a public spelling (``parameter_source``) is named by that
    spelling rather than the internal field it folds to.
    """
    if field_name in STEBBS_PHYSICS_ENUM_FIELDS:
        public = _STEBBS_PUBLIC_NAMES.get(field_name, field_name)
        return f"model.physics.stebbs.{public}"
    return f"model.physics.{_PHYSICS_PUBLIC_NAMES.get(field_name, field_name)}"


def resolve_scalar_name(field_name: str, name: str) -> int:
    """Resolve a registered human-readable physics method name to its code."""
    table = _ALIAS_TO_CODE.get(field_name, {})
    key = name.strip().lower()
    if key in table:
        return table[key]
    hint = ""
    families = PHYSICS_FAMILIES.get(field_name)
    if families and key in families:
        # The name is a scheme *family* (e.g. net_radiation: narp / spartacus)
        # that spans several codes, so it cannot resolve to a single scalar.
        # Point the user at the nested form instead of a bare scalar.
        nested = (
            f"{{{key}: {{ldown: air}}}}"
            if field_name == "net_radiation"
            else "{heat: J11, co2: {anthropogenic: detailed, biogenic: rectangular}}"
        )
        hint = (
            f" {name!r} is a scheme family for '{field_name}'; give it in the "
            f"nested form, e.g. {field_name}: {nested}."
        )
    elif field_name in {"net_radiation", "emissions"}:
        hint = " Orthogonal decomposed mappings are also accepted for this field."
    raise InvalidFieldValue(
        _physics_field_path(field_name),
        f"'{field_name}' got unknown scheme name {name!r}; "
        f"valid names: {_valid_names(field_name)}.{hint}",
        code="scheme.unknown_name",
    )


def _valid_names(field_name: str) -> list[str]:
    """List the names of *field_name* the model accepts, for an error message."""
    refused = {*UNNAMED_CODES.get(field_name, ()), *REFUSED_CODES.get(field_name, ())}
    return sorted(
        name
        for name, code in _ALIAS_TO_CODE.get(field_name, {}).items()
        if code not in refused
    )


def refuse_unknown_code(field_name: str, value: Any) -> None:
    """Refuse an integer that was never a code of *field_name*, by its names.

    The enum's own error would list the codes, which a configuration file can
    no longer use (gh#2913). Anything that is not a whole number is left to it.
    """
    code = value.get("value") if isinstance(value, Mapping) else value
    if isinstance(code, bool) or not isinstance(code, Integral):
        return
    if int(code) not in _CODE_TO_CANONICAL[field_name]:
        raise InvalidFieldValue(
            _physics_field_path(field_name),
            f"'{field_name}' got {code}, which is not one of its options; "
            f"valid names: {_valid_names(field_name)}.",
            code="scheme.unknown_name",
        )


def _coerce_scalar_name(field_name: str, value: Any) -> Any:
    """Collapse bare or RefValue-wrapped readable names to ``{value: code}``."""
    if isinstance(value, str):
        if not value.strip():
            return value
        return {"value": resolve_scalar_name(field_name, value)}
    if isinstance(value, Mapping) and isinstance(value.get("value"), str):
        if not value["value"].strip():
            return value
        flat = dict(value)
        flat["value"] = resolve_scalar_name(field_name, value["value"])
        return flat
    return value


def _not_a_family_option(field_name: str, family: str, given: Any) -> ValueError:
    """Say that *family* names no option, with the forms a file may use."""
    from .physics_written import option_text  # ruff: ignore[import-outside-top-level]

    codes = PHYSICS_FAMILIES[field_name][family] - set(REFUSED_CODES.get(field_name, ()))
    texts = [f"`{field_name}: {option_text(field_name, code)}`" for code in sorted(codes)]
    advice = "" if not texts else f" Write {'one of: ' * (len(texts) > 1)}{', '.join(texts)}."
    return ValueError(
        f"'{field_name}.{family}' does not name one of its options (got {given!r}).{advice}"
    )


def _coerce_family_tag(field_name: str, value: Mapping[str, Any]) -> Any:
    families = PHYSICS_FAMILIES[field_name]
    matched = [key for key in families if key in value]
    if not matched:
        return value

    if len(matched) > 1:
        raise ValueError(
            f"'{field_name}' received multiple family tags ({matched}); "
            f"supply exactly one of {sorted(families)}."
        )

    family = matched[0]
    foreign = [key for key in value if key not in {family, "ref"}]
    if foreign:
        raise ValueError(
            f"'{field_name}.{family}' cannot be combined with sibling keys "
            f"{foreign}. Move the family tag to the top level or drop the "
            f"other keys."
        )

    inner = value[family]
    if not isinstance(inner, Mapping) or "value" not in inner:
        raise _not_a_family_option(field_name, family, inner)

    inner_foreign = [key for key in inner if key not in {"value", "ref"}]
    if inner_foreign:
        raise ValueError(
            f"'{field_name}.{family}' cannot be combined with inner keys "
            f"{inner_foreign}. Move scheme-owned sub-options outside the "
            f"family value form."
        )

    code = inner["value"]
    if isinstance(code, Enum):
        code = code.value

    if isinstance(code, bool):
        code_int = int(code)
    elif isinstance(code, Integral):
        code_int = int(code)
    elif isinstance(code, Real):
        code_real = float(code)
        if not code_real.is_integer():
            raise _not_a_family_option(field_name, family, code)
        code_int = int(code_real)
    else:
        raise _not_a_family_option(field_name, family, code)

    if code_int not in families[family]:
        raise _not_a_family_option(field_name, family, code_int)

    flat: dict[str, Any] = {"value": code_int}
    inner_ref = inner.get("ref") if isinstance(inner, Mapping) else None
    outer_ref = value.get("ref") if isinstance(value, Mapping) else None
    carried = inner_ref if inner_ref is not None else outer_ref
    if carried is not None:
        flat["ref"] = carried
    return flat


def flatten_physics_in_config(data: Any) -> Any:
    """Rewrite supported readable physics inputs to flat ``{value: N}`` mappings.

    The raw-dict validation pipeline predates these readable names and expects
    enum fields to look like RefValue mappings. This mutates and returns
    ``data``; malformed values are left for the normal validators to report.
    """
    if not isinstance(data, Mapping):
        return data
    model = data.get("model")
    if not isinstance(model, Mapping):
        return data
    physics = model.get("physics")
    if not isinstance(physics, dict):
        return data

    # The loader's own folds, in its order (fold_physics_spellings). Only the
    # current spellings are folded; the 2026.5 nested
    # ``storage_heat.ohm_inc_qf`` form is the converter's job (gh#2671), so a
    # current file that still carries it gets the loader's refusal from
    # validate too. The constant split fraction stays the flat ModelPhysics
    # field: the science fixes write this flattened dict as the updated YAML,
    # and dropping it would silently reset the fraction to its 0.5 default on
    # the next run. A value written in two places is refused here as the
    # loader refuses it; any other malformed form is left for the validators.
    for fold in _PHYSICS_SPELLING_FOLDS:
        try:
            fold(physics, "ModelPhysics")
        except SpellingClashError:
            raise
        except (TypeError, ValueError):
            pass

    for field_name in MODEL_PHYSICS_ENUM_FIELDS:
        if field_name not in physics:
            continue
        try:
            value = coerce_orthogonal_to_flat(field_name, physics[field_name])
            physics[field_name] = coerce_nested_to_flat(field_name, value)
        except (TypeError, ValueError):
            pass

    stebbs = physics.get("stebbs")
    if isinstance(stebbs, dict) and "value" not in stebbs:
        fold_stebbs_public_key_aliases(stebbs, "StebbsPhysics")
        for field_name in STEBBS_PHYSICS_ENUM_FIELDS:
            if field_name not in stebbs:
                continue
            try:
                stebbs[field_name] = coerce_nested_to_flat(
                    field_name,
                    stebbs[field_name],
                )
            except (TypeError, ValueError):
                pass

    return data


def coerce_nested_to_flat(field_name: str, value: Any) -> Any:
    """Collapse accepted readable/family physics inputs to ``{value: N}``.

    Parameters
    ----------
    field_name : str
        ModelPhysics field name (e.g. ``"net_radiation"``).
    value : Any
        Raw input from YAML / dict. Unknown shapes pass through untouched
        so Pydantic can report a consistent error.

    Returns
    -------
    Any
        ``{"value": N}`` (plus any ``ref`` the nested dict carried) when a
        family tag was detected; otherwise ``value`` unchanged.

    Raises
    ------
    ValueError
        When the input carries an unknown scalar name, multiple family tags,
        combines a family tag with other sibling keys, the inner mapping lacks
        ``value``, or the numeric code does not belong to the declared family.
    """
    if field_name not in PHYSICS_ENUM_FIELDS:
        return value

    value = _coerce_scalar_name(field_name, value)
    if not isinstance(value, Mapping):
        return value

    # RefValue takes keyword arguments. Reject non-string keys here so
    # both source inspection and model validation report a field error.
    if any(not isinstance(key, str) for key in value):
        raise ValueError(f"'{field_name}' expects string keys.")

    if field_name in PHYSICS_FAMILIES:
        return _coerce_family_tag(field_name, value)

    return value


# -- Ledger-backed raw physics readers (#2690) --

_MISSING = object()


def _modelphysics_all_renames() -> tuple[dict[str, str], dict[str, str]]:
    """Return ``(old -> current, current -> preferred_legacy)`` for ModelPhysics."""
    merged = {
        **raw_reader_renames("ModelPhysics"),
        **bridge_renames("ModelPhysics", own_only=True),
    }
    reverse = {new: old for old, new in merged.items()}
    # Updating an existing key does not move its insertion position. Prefer
    # bridge spellings explicitly, independent of the merged ledger order.
    reverse.update(bridge_columns("ModelPhysics"))
    return merged, reverse


def read_renamed_key(
    data: Mapping[str, Any],
    name: str,
    *,
    renames: Mapping[str, str] | None = None,
    reverse_renames: Mapping[str, str] | None = None,
    default: Any = None,
):
    """Read a renamed key from a raw mapping, accepting current or ledger aliases."""
    if not isinstance(data, Mapping):
        return default

    if renames is None:
        renames = raw_reader_renames()
        if reverse_renames is None:
            reverse_renames = raw_reader_reverse_names()
    reverse = (
        reverse_renames
        if reverse_renames is not None
        else {v: k for k, v in renames.items()}
    )

    entry = data.get(name, _MISSING)
    if entry is not _MISSING:
        return entry

    legacy_name = reverse.get(name)
    if legacy_name is not None and legacy_name in data:
        return data[legacy_name]

    renamed_name = renames.get(name)
    if renamed_name is not None and renamed_name in data:
        return data[renamed_name]

    for old_key, new_key in renames.items():
        if new_key == name and old_key in data:
            return data[old_key]

    return default


def unwrap_read_entry(
    container: Any, name: str, entry: Any, default: Any = None
):
    """Unwrap a value read by name (orthogonal/family physics forms and RefValue)."""
    try:
        entry = coerce_orthogonal_to_flat(name, entry)
        entry = coerce_nested_to_flat(name, entry)
    except ValueError:
        if isinstance(container, Mapping) and name in container:
            raise
        return default
    if isinstance(entry, Mapping) and "value" in entry:
        return entry["value"]
    return entry


def _copy_physics_keys(physics: Mapping[str, Any], *names: str) -> dict[str, Any]:
    """Copy the entries written under any spelling of *names*, and no others."""
    return {
        key: physics[key]
        for name in names
        for key in spellings_of("ModelPhysics", name)
        if key in physics
    }


def read_physics_key(
    physics: Mapping[str, Any], new_name: str, default: Any = None
):
    """Read a physics key from raw YAML, accepting current name or ledger alias."""
    if new_name in {"storage_heat", "ohm_inc_qf"} and isinstance(
        physics, Mapping
    ):
        copied = _copy_physics_keys(physics, "storage_heat")
        storage = copied.get("storage_heat")
        # The flat switch matters only where it is asked for, or where a nested
        # ``ohm`` block states the same choice.
        if new_name == "ohm_inc_qf" or (
            isinstance(storage, Mapping) and "ohm" in storage
        ):
            copied |= _copy_physics_keys(physics, "ohm_inc_qf")
        physics = copied
        fold_storage_heat_ohm_inc_qf(
            physics, "ModelPhysics", legacy_nested=False
        )
    if new_name == "kdown_split_method" and isinstance(physics, Mapping):
        physics = _copy_physics_keys(physics, "kdown_split_method")
        fold_kdown_split_constant_direct_fraction(
            physics, "ModelPhysics", store_fraction=False
        )

    renames, reverse = _modelphysics_all_renames()
    entry = read_renamed_key(
        physics,
        new_name,
        renames=renames,
        reverse_renames=reverse,
        default=default,
    )
    return unwrap_read_entry(physics, new_name, entry, default)
