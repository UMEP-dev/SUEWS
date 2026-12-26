"""Orthogonal physics option input forms.

This module widens accepted YAML input while keeping the canonical internal
representation flat. Supported decompositions live here rather than in the
family-tag registry because they split one integer code across multiple axes.
"""

from __future__ import annotations

from collections.abc import Mapping
from enum import Enum
from typing import Any

from supy.data_model.core.field_names import spellings_of

from .field_errors import InvalidFieldValue
from .field_names import known_spellings

_MISSING = object()

_NARP_CODES: dict[tuple[str, str], int] = {
    ("observed", "standard"): 1,
    ("cloud", "standard"): 2,
    ("air", "standard"): 3,
    ("observed", "surface"): 11,
    ("cloud", "surface"): 12,
    ("air", "surface"): 13,
    ("observed", "zenith"): 100,
    ("cloud", "zenith"): 200,
    ("air", "zenith"): 300,
}

_SPARTACUS_CODES: dict[str, int] = {
    "observed": 1001,
    "cloud": 1002,
    "air": 1003,
}

_EMISSIONS_HEAT_CODES: dict[str, int] = {
    "l11": 1,
    "j11": 2,
    "l11_updated": 3,
}

_EMISSIONS_ANTHROPOGENIC_OFFSETS: dict[str, int] = {
    "none": 0,
    "qf_linked": 0,
    "detailed": 3,
}

_EMISSIONS_BIOGENIC_OFFSETS: dict[str, int] = {
    "none": 0,
    "rectangular": 10,
    "bellucco_local": 20,
    "bellucco_general": 30,
    "conductance": 40,
}

_STORAGE_HEAT_FAMILIES = frozenset({
    "observed",
    "ohm",
    "anohm",
    "estm",
    "ehc",
    "dyohm",
    "stebbs",
    "dyohm_building",
})
_REFVALUE_KEYS = frozenset({"value", "ref"})
_STORAGE_HEAT_QF_KEYS = ("include_qf", *spellings_of("ModelPhysics", "ohm_inc_qf"))
_KDOWN_CONSTANT_FRACTION_KEY = "sw_dn_direct_frac"


class SpellingClashError(ValueError):
    """One value written in two places of a physics block.

    The removals tuple includes every lower-ranked path in a multi-way clash.
    The two places are either two spellings of one field (``snow`` beside
    ``snow_use``) or two forms of one value (flat ``ohm_inc_qf`` beside
    nested ``storage_heat.ohm.include_qf``). Every loader fold that refuses
    such a block raises this type; the validator reports every clash once,
    at its entry (gh#2671), by running those same folds, and its checks then
    read the document without the place to remove.

    ``key`` is ``(class_name, keep, remove)``: the block's class, the place
    to keep and the place to remove, each a dotted path inside the block.
    ``message`` keeps the fold's own wording; without it the message names
    the two spellings and asks for ``keep``.
    """

    def __init__(
        self,
        class_name: str,
        keep: str,
        remove: str,
        message: str | None = None,
        additional: tuple[str, ...] = (),
    ):
        self.class_name = class_name
        self.keep = keep
        self.remove = remove
        self.removals = (remove, *additional)
        super().__init__(
            message
            if message is not None
            else (
                f"{class_name}: both '{keep}' and '{remove}' are present. "
                f"Use only '{keep}'."
            )
        )

    def __reduce__(self):
        return (type(self), (*self.key, str(self), self.removals[1:]))

    @property
    def key(self) -> tuple[str, str, str]:
        """``(class_name, keep, remove)``: which two places clashed."""
        return (self.class_name, self.keep, self.remove)


def _unwrap_enum_scalar(value: Any) -> Any:
    """Unwrap an ``Enum`` to its underlying scalar value."""
    if isinstance(value, Enum):
        return value.value
    return value


def _token(mapping: Mapping[str, Any], key: str, context: str) -> str | None:
    raw = mapping.get(key, _MISSING)
    if raw is _MISSING:
        return None
    raw = _unwrap_enum_scalar(raw)
    if not isinstance(raw, str) or not raw.strip():
        raise ValueError(f"'{context}.{key}' must be a non-empty string token.")
    return raw.strip().lower()


def _reject_foreign_keys(
    mapping: Mapping[str, Any], allowed: set[str], context: str
) -> None:
    foreign = [repr(key) for key in mapping if key not in allowed]
    if foreign:
        raise ValueError(f"'{context}' cannot be combined with sibling keys {foreign}.")


def storage_heat_qf_paths(values):
    """Written OHM choices in priority order, even for a single choice."""
    current, legacy = [], []
    flat_names = _STORAGE_HEAT_QF_KEYS[1:]
    for parent in spellings_of("ModelPhysics", "storage_heat"):
        storage = values.get(parent)
        if not isinstance(storage, Mapping):
            continue
        inner = storage.get("ohm")
        if isinstance(inner, Mapping):
            current.extend(
                f"{parent}.ohm.{key}" for key in _STORAGE_HEAT_QF_KEYS if key in inner
            )
        legacy.extend(f"{parent}.{key}" for key in flat_names if key in storage)
    return current, legacy, [key for key in flat_names if key in values]


def check_storage_heat_qf_paths(values: dict, class_name: str) -> dict:
    """Rank all written OHM paths before the loader checks sibling keys.

    Prefer the current family, then the former nested location, then flat
    keys. Within each location the ledger lists the canonical name first.
    Simple pairs already handled by the loader keep its exact diagnostic.
    """
    current, legacy, flat = storage_heat_qf_paths(values)
    paths = current + legacy + flat
    historical = any(not path.startswith("storage_heat.") for path in current + legacy)
    if len(paths) > 2 or (current and legacy) or (historical and len(paths) > 1):
        keep, remove, *others = paths
        raise SpellingClashError(
            class_name,
            keep,
            remove,
            f"{class_name}: multiple OHMIncQF spellings ({', '.join(paths)}). "
            f"Use only '{keep}'.",
            tuple(others),
        )
    return fold_storage_heat_ohm_inc_qf(values, class_name)


def fold_storage_heat_ohm_inc_qf(
    values: dict, class_name: str, *, legacy_nested: bool = True
) -> dict:
    """Move ``storage_heat.ohm.include_qf`` to the canonical flat field.

    ``OHMIncQF`` is a sub-choice of the storage heat calculation, but the
    stable internal and Fortran-facing surface still stores it as the flat
    ``ohm_inc_qf`` field. This fold lets YAML expose the semantic ownership
    without changing downstream state layout.

    ``legacy_nested`` also folds the 2026.5 (release 2026.6.5) spelling
    ``storage_heat.ohm_inc_qf`` / ``storage_heat.ohmincqf``; the strict
    loader passes ``False`` because the converter owns that spelling.
    """
    storage = values.get("storage_heat")
    if not isinstance(storage, Mapping):
        return values

    if "ohm" in storage and isinstance(storage["ohm"], Mapping):
        folded = _fold_storage_heat_ohm_block(storage, values, class_name)
        if folded:
            return values

    if not legacy_nested:
        return values
    return fold_legacy_nested_storage_heat_qf(values, class_name)


def fold_legacy_nested_storage_heat_qf(values: dict, class_name: str) -> dict:
    """Move the 2026.5 ``storage_heat.ohm_inc_qf`` spelling to the flat field."""
    storage = values.get("storage_heat")
    if not isinstance(storage, Mapping):
        return values

    qf_keys = [
        key
        for key in known_spellings("ModelPhysics", "ohm_inc_qf", own_only=True)
        if key in storage
    ]
    if not qf_keys:
        return values
    if len(qf_keys) > 1:
        raise SpellingClashError(
            class_name,
            f"storage_heat.{qf_keys[0]}",
            f"storage_heat.{qf_keys[1]}",
            f"{class_name}: storage_heat contains multiple OHMIncQF spellings "
            f"({', '.join(qf_keys)}). Use only 'storage_heat.ohm.include_qf'.",
        )
    _refuse_flat_beside_nested_qf(values, f"storage_heat.{qf_keys[0]}", class_name)

    block = dict(storage)
    qf_key = qf_keys[0]
    qf_value = block.pop(qf_key)

    if "scheme" in block:
        _reject_foreign_keys(block, {"scheme", "ref"}, "storage_heat")
        folded: dict[str, Any] = {"value": block["scheme"]}
        if "ref" in block:
            folded["ref"] = block["ref"]
        values["ohm_inc_qf"] = qf_value
        values["storage_heat"] = folded
        return values

    keys = set(block)
    if not keys:
        raise ValueError(
            f"{class_name}: nested 'storage_heat.ohm_inc_qf' requires either "
            "'storage_heat.scheme', a storage heat family tag, or "
            "'storage_heat.value'."
        )
    if keys <= _REFVALUE_KEYS:
        values["ohm_inc_qf"] = qf_value
        values["storage_heat"] = block
        return values

    matched = keys & _STORAGE_HEAT_FAMILIES
    if matched:
        foreign = keys - matched - {"ref"}
        if foreign:
            raise ValueError(
                f"{class_name}: 'storage_heat' family form cannot be combined "
                f"with sibling keys {sorted(foreign)}."
            )
        values["ohm_inc_qf"] = qf_value
        values["storage_heat"] = block
        return values

    raise ValueError(
        f"{class_name}: nested 'storage_heat.ohm_inc_qf' requires either "
        "'storage_heat.scheme', a storage heat family tag, or 'storage_heat.value'."
    )


def fold_kdown_split_constant_direct_fraction(
    values: dict, class_name: str, *, store_fraction: bool = True
) -> dict:
    """Move ``kdown_split_method.constant.sw_dn_direct_frac`` to its flat store.

    The public YAML owns the constant direct/diffuse split fraction under the
    constant method selector, mirroring ``storage_heat.ohm.include_qf``.
    """
    split = values.get("kdown_split_method")
    if not isinstance(split, Mapping) or "constant" not in split:
        return values

    flat_key = "sw_dn_direct_frac"
    nested = split["constant"]
    if (
        store_fraction
        and flat_key in values
        and isinstance(nested, Mapping)
        and _KDOWN_CONSTANT_FRACTION_KEY in nested
    ):
        raise SpellingClashError(
            class_name,
            f"kdown_split_method.constant.{_KDOWN_CONSTANT_FRACTION_KEY}",
            flat_key,
            f"{class_name}: both flat '{flat_key}' and nested "
            "'kdown_split_method.constant.sw_dn_direct_frac' are present. "
            "Use only the nested form.",
        )

    outer_foreign = [key for key in split if key not in {"constant", "ref"}]
    if outer_foreign:
        raise ValueError(
            f"{class_name}: 'kdown_split_method.constant' cannot be combined "
            f"with sibling keys {sorted(outer_foreign)}."
        )

    block = split["constant"]
    if not isinstance(block, Mapping):
        raise ValueError(
            f"{class_name}: 'kdown_split_method.constant' must be a mapping "
            "with 'sw_dn_direct_frac'."
        )
    block = dict(block)

    if _KDOWN_CONSTANT_FRACTION_KEY not in block:
        raise ValueError(
            f"{class_name}: 'kdown_split_method.constant' requires 'sw_dn_direct_frac'."
        )

    fraction_value = block.pop(_KDOWN_CONSTANT_FRACTION_KEY)
    inner_foreign = [key for key in block if key != "ref"]
    if inner_foreign:
        raise ValueError(
            f"{class_name}: 'kdown_split_method.constant' cannot be combined "
            f"with inner keys {sorted(inner_foreign)}."
        )

    if store_fraction:
        values[flat_key] = fraction_value

    folded: dict[str, Any] = {"value": "constant"}
    inner_ref = block.get("ref")
    outer_ref = split.get("ref")
    carried = inner_ref if inner_ref is not None else outer_ref
    if carried is not None:
        folded["ref"] = carried
    values["kdown_split_method"] = folded
    return values


def _refuse_flat_beside_nested_qf(
    values: Mapping, nested: str, class_name: str
) -> None:
    """Refuse a flat OHMIncQF spelling beside the nested one at *nested*."""
    flat_qf_keys = [
        key
        for key in known_spellings("ModelPhysics", "ohm_inc_qf", own_only=True)
        if key in values
    ]
    if flat_qf_keys:
        raise SpellingClashError(
            class_name,
            nested,
            flat_qf_keys[0],
            f"{class_name}: both flat '{flat_qf_keys[0]}' and nested "
            f"'{nested}' are present. Use only the nested form.",
        )


def _fold_storage_heat_ohm_block(
    storage: Mapping[str, Any], values: dict, class_name: str
) -> bool:
    """Fold ``storage_heat.ohm.include_qf`` to storage heat + OHMIncQF."""
    ohm_block = dict(storage["ohm"])
    qf_keys = [key for key in _STORAGE_HEAT_QF_KEYS if key in ohm_block]
    if not qf_keys:
        return False
    if len(qf_keys) > 1:
        keep = "include_qf" if "include_qf" in qf_keys else qf_keys[0]
        remove = next(key for key in qf_keys if key != keep)
        raise SpellingClashError(
            class_name,
            f"storage_heat.ohm.{keep}",
            f"storage_heat.ohm.{remove}",
            f"{class_name}: storage_heat.ohm contains multiple OHMIncQF spellings "
            f"({', '.join(qf_keys)}). Use only 'storage_heat.ohm.include_qf'.",
        )
    _refuse_flat_beside_nested_qf(values, f"storage_heat.ohm.{qf_keys[0]}", class_name)

    outer_foreign = [key for key in storage if key not in {"ohm", "ref"}]
    if outer_foreign:
        raise ValueError(
            f"{class_name}: 'storage_heat.ohm' cannot be combined with sibling "
            f"keys {sorted(outer_foreign)}."
        )

    qf_key = qf_keys[0]
    qf_value = ohm_block.pop(qf_key)
    if qf_key == "include_qf":
        qf_value = _normalise_include_qf(qf_value)

    inner_foreign = [key for key in ohm_block if key != "ref"]
    if inner_foreign:
        raise ValueError(
            f"{class_name}: 'storage_heat.ohm' cannot be combined with inner "
            f"keys {sorted(inner_foreign)}."
        )

    folded: dict[str, Any] = {"value": "ohm"}
    if "ref" in ohm_block:
        folded["ref"] = ohm_block["ref"]
    elif "ref" in storage:
        folded["ref"] = storage["ref"]
    values["storage_heat"] = folded
    values["ohm_inc_qf"] = qf_value
    return True


def include_qf_token(value: Any) -> str | None:
    """Map public ``include_qf`` predicate values to the OHMIncQF selector."""
    value = _unwrap_enum_scalar(value)
    if isinstance(value, bool):
        return "include" if value else "exclude"
    if isinstance(value, int) and value in {0, 1}:
        return "include" if value else "exclude"
    if isinstance(value, str):
        token = value.strip().lower()
        if token in {"include", "included", "true", "yes", "y", "on", "1"}:
            return "include"
        if token in {"exclude", "excluded", "false", "no", "n", "off", "0"}:
            return "exclude"
    return None


def _normalise_include_qf(value: Any) -> str:
    token = include_qf_token(value)
    if token is not None:
        return token
    absent = _unwrap_enum_scalar(value) is None
    raise InvalidFieldValue(
        "model.physics.storage_heat.ohm.include_qf",
        "'storage_heat.ohm.include_qf' expects a boolean or one of "
        "'include'/'exclude'.",
        code="field.needed_by_scheme" if absent else "scheme.unknown_name",
    )


def _coerce_net_radiation(value: Mapping[str, Any]) -> dict[str, Any]:
    value = _normalise_net_radiation_shape(value)
    scheme = _token(value, "scheme", "net_radiation")
    if scheme is None:
        raise ValueError("'net_radiation.scheme' is required.")

    if scheme == "forcing":
        _reject_foreign_keys(value, {"scheme", "ref"}, f"net_radiation.{scheme}")
        code = 0
    elif scheme == "narp":
        _reject_foreign_keys(
            value, {"scheme", "ldown", "variant", "ref"}, f"net_radiation.{scheme}"
        )
        ldown = _token(value, "ldown", f"net_radiation.{scheme}")
        if ldown is None:
            raise ValueError(
                f"'net_radiation.{scheme}' requires 'ldown' (observed, cloud, or air)."
            )
        variant = _token(value, "variant", f"net_radiation.{scheme}") or "standard"
        code = _NARP_CODES.get((ldown, variant))
        if code is None:
            raise ValueError(
                f"'net_radiation.{scheme}' does not support "
                f"ldown={ldown!r}, variant={variant!r}."
            )
    elif scheme == "spartacus":
        _reject_foreign_keys(
            value, {"scheme", "ldown", "ref"}, f"net_radiation.{scheme}"
        )
        ldown = _token(value, "ldown", f"net_radiation.{scheme}")
        if ldown is None:
            raise ValueError(
                f"'net_radiation.{scheme}' requires 'ldown' (observed, cloud, or air)."
            )
        code = _SPARTACUS_CODES.get(ldown)
        if code is None:
            raise ValueError(
                f"'net_radiation.{scheme}' does not support ldown={ldown!r}."
            )
    else:
        raise ValueError(
            "'net_radiation.scheme' must be one of 'forcing', 'narp', or 'spartacus'."
        )

    flat: dict[str, Any] = {"value": code}
    ref = value.get("ref")
    if ref is not None:
        flat["ref"] = ref
    return flat


def _normalise_net_radiation_shape(value: Mapping[str, Any]) -> Mapping[str, Any]:
    """Accept ``net_radiation.<scheme>`` in addition to ``scheme: <name>``."""
    if "scheme" in value:
        return value

    scheme_keys = [key for key in ("forcing", "narp", "spartacus") if key in value]
    if not scheme_keys:
        return value
    if len(scheme_keys) > 1:
        raise ValueError(
            "'net_radiation' received multiple scheme keys "
            f"({', '.join(scheme_keys)}); supply exactly one."
        )

    scheme = scheme_keys[0]
    raw_options = value[scheme]
    if not isinstance(raw_options, Mapping) or "value" in raw_options:
        return value

    foreign = [key for key in value if key not in {scheme, "ref"}]
    if foreign:
        raise ValueError(
            f"'net_radiation.{scheme}' cannot be combined with sibling keys "
            f"{sorted(foreign)}."
        )

    normalised = {"scheme": scheme, **raw_options}
    if "ref" in value and "ref" not in normalised:
        normalised["ref"] = value["ref"]
    return normalised


def _emissions_code(heat: str, anthropogenic: str, biogenic: str) -> int:
    if heat == "stebbs":
        if anthropogenic == "none" and biogenic == "none":
            return 7
        raise ValueError(
            "STEBBS building heat (emissions.heat=stebbs) does not support CO2 "
            "coupling; set both emissions.co2 axes to 'none'."
        )

    if heat == "observed":
        if anthropogenic == "none" and biogenic == "none":
            return 0
        raise ValueError(
            "'emissions.heat=observed' cannot be combined with CO2 axes; "
            "use modelled heat when CO2 is enabled."
        )

    heat_code = _EMISSIONS_HEAT_CODES.get(heat)
    if heat_code is None:
        raise ValueError(
            "'emissions.heat' must be one of 'observed', 'l11', 'j11', "
            "'l11_updated', or 'stebbs'."
        )

    if anthropogenic == "none" and biogenic == "none":
        return heat_code

    anthro_offset = _EMISSIONS_ANTHROPOGENIC_OFFSETS.get(anthropogenic)
    if anthro_offset is None:
        raise ValueError(
            "'emissions.co2.anthropogenic' must be one of 'none', "
            "'qf_linked', or 'detailed'."
        )

    biogenic_offset = _EMISSIONS_BIOGENIC_OFFSETS.get(biogenic)
    if biogenic_offset is None:
        raise ValueError(
            "'emissions.co2.biogenic' must be one of 'none', 'rectangular', "
            "'bellucco_local', 'bellucco_general', or 'conductance'."
        )

    if biogenic == "none":
        # The detailed anthropogenic branch also runs without a biogenic model
        # (codes 4 to 6); the QF-linked CO2 only exists beside one (gh#2890).
        if anthropogenic == "detailed":
            return heat_code + anthro_offset
        raise ValueError(
            f"'emissions.co2.anthropogenic: {anthropogenic}' requires a biogenic "
            "CO2 family."
        )

    if anthropogenic == "none":
        raise ValueError(
            "Biogenic CO2 EmissionsMethod families also calculate "
            "anthropogenic CO2; choose 'qf_linked' or 'detailed'."
        )

    return biogenic_offset + heat_code + anthro_offset


def _coerce_emissions(value: Mapping[str, Any]) -> dict[str, Any]:
    _reject_foreign_keys(value, {"heat", "co2", "ref"}, "emissions")

    heat = _token(value, "heat", "emissions")
    if heat is None:
        raise ValueError("'emissions' orthogonal form requires 'heat'.")

    raw_co2 = value.get("co2", _MISSING)
    if raw_co2 is _MISSING:
        anthropogenic = "none"
        biogenic = "none"
    else:
        if not isinstance(raw_co2, Mapping):
            raise ValueError("'emissions.co2' must be a mapping.")
        _reject_foreign_keys(raw_co2, {"anthropogenic", "biogenic"}, "emissions.co2")
        anthropogenic = _token(raw_co2, "anthropogenic", "emissions.co2") or "none"
        biogenic = _token(raw_co2, "biogenic", "emissions.co2") or "none"

    flat: dict[str, Any] = {"value": _emissions_code(heat, anthropogenic, biogenic)}
    ref = value.get("ref")
    if ref is not None:
        flat["ref"] = ref
    return flat


def coerce_orthogonal_to_flat(field_name: str, value: Any) -> Any:
    """Collapse supported orthogonal physics input to ``{"value": N}``.

    Unknown fields and non-orthogonal shapes pass through unchanged so the
    existing family-tag and RefValue validators keep their current behaviour.
    """
    if not isinstance(value, Mapping):
        return value

    if field_name == "net_radiation":
        normalised = _normalise_net_radiation_shape(value)
        if "scheme" in normalised:
            return _coerce_net_radiation(normalised)
        return value

    if field_name == "emissions" and ("heat" in value or "co2" in value):
        return _coerce_emissions(value)

    return value
