"""Read conditions declared on the YAML data model (``read_when``).

A field of the data model is not always read. Whether it is depends on model
switches (``model.physics.storage_heat``, ``model.physics.stebbs.enabled``) and,
for a few fields, on site data (land-cover fractions, irrigation day flags).
That condition is stated here, as plain data in each field's
``json_schema_extra``, beside the field's unit and description, so there is one
statement of it and no separate graph to maintain (gh#2672). The validator's
activation graph is compiled from these declarations by
``supy.data_model.validation.read_conditions``; it is never stored.

What "read" means: a field is *read* in a configuration when the running
model reads it there, that is, when a value supplied for it changes what the
model computes, or leaving it out stops the run. A value the model only checks
for form (type, range, list length) and otherwise ignores is not read, and
neither is a value only carried through unchanged to an output or a saved
state. "The running model" is the YAML route: the configuration as dumped by
``SUEWSConfig``, the Rust bridge that parses it, the Fortran kernel, and the
Python steps that prepare kernel inputs from it (for example the observed
soil-moisture conversion in ``supy.util._forcing``). The legacy table route
is not described.

Two layers are declared:

- ``read_when``: the field is read (it changes a result, or leaving it out
  stops the run).
- ``required_when``: the run stops when the field has no value in the input
  the model receives, that is, the configuration after ``SUEWSConfig`` has
  filled in its defaults (what it dumps for the bridge). A field with a
  default is therefore missing only when the default is null or the value is
  set to null; omitting it from a user's YAML is not by itself missing. It is
  declared only where that has been checked against the model source; a
  field without it makes no statement about presence (its type and default
  still apply). The presence condition is always ANDed with the field's read
  condition, so a field is never required where it is not read.

Direction of the two layers. A condition is written over switches and site
data, but the source sometimes decides on something that vocabulary cannot
name: whether a coefficient holds a valid number or a sentinel, whether a
layer thickness is the -999 sentinel, a list position, a default the bridge
fills in. Each layer then errs one way only:

- ``read_when`` says where the model *may* read the field. It never says
  unread where the source reads it, and may say read where the source
  decides on such a value. A validator that trusts it loses at most a note
  that a supplied value goes unused.
- ``required_when`` says where leaving the field out *certainly* stops the
  run. It never says required where omission succeeds, and may say nothing
  or not-required where the source decides on such a value. A validator
  that trusts it at most leaves the error to the bridge or the kernel; it
  never reports a value as missing that the model can run without.

Both are stated for the positions the model uses: entries of a list beyond
the length the model reads (roof and wall entries beyond ``nlayer``) are a
question of shape for the reader, not of these conditions. Each place found
where a declaration says read and the source does not is listed, with the
source line it rests on, in ``test/unit/test_read_conditions.py``
(``_DECLARED_OVER_INCLUSIONS``); the list is what review has found, not a
proof that there are no others.

The reference for both is the model source, not the validator. The
validator's in-memory engine and its Phase A pre-check keep predicates of
their own; ``test/unit/test_read_conditions.py`` compares the declarations
with the engine's and names each place where the source and the engine
differ, with the source lines.

Stored form (plain data, no callables)::

    {"read_when": {"any_of": [[atom, ...], ...]}}

``any_of`` lists conjunctions; a conjunction is a list of atoms that must all
hold. ``{"any_of": [[]]}`` (one empty conjunction) means always read;
``{"any_of": []}`` means never read. An atom is one of::

    {"path": P, "in": [v, ...]}        value of P is one of the values
    {"path": P, "not_in": [v, ...]}    value of P is none of the values
    {"path": P, "gt": x}               value of P is greater than x
    {"path": P, "lt": x}               value of P is less than x
    {"sum": [P, ...], "gt": x}         sum of the values is greater than x
    {"sum": [P, ...], "lt": x}         sum of the values is less than x

A switch value is spelled as the public YAML spells it (``"ehc"``,
``"ldown_ss_air"``); the compiler resolves it with the validator's own name
resolver and rejects a name the switch does not have. Booleans stay booleans.

Paths use the vocabulary of the rule footprints: ``model.physics.<switch>``
for a model switch, ``sites.*.<...>`` for site data, where ``*`` stands for the
field's own site. A path starting with ``.`` is relative to the model that
holds the declaration (``.sfr`` is the ``sfr`` of the same surface); it is
compiled to the full pattern.

Where a declaration sits, and how they combine:

- On a field: ``Field(json_schema_extra={"read_when": ...})``.
- On a class, as the default for every field of the class that has no
  declaration of its own: ``model_config = ConfigDict(json_schema_extra=
  {"read_when": ...})``. A field's own declaration replaces the class default.
- On a field holding a model or a list of models, under ``read_when_fields``:
  ``{"read_when_fields": {"child": {...}}}`` adds a condition to one field of
  the held model at this position only (the same class can be read
  differently in two positions).

``required_when`` is written on a field, or for one field of a held model at
one position under ``required_when_fields``, in the same way; it has no class
default.

Whatever a field states (its own declaration or the class default) is ANDed
with everything above it: the condition of the field that holds its model, and
any ``read_when_fields`` entry that position adds for it. A block declared
unread therefore makes everything inside it unread.

The helpers below only build that data, so that declarations in the source
stay short; the stored value is what they return.
"""

from __future__ import annotations

from typing import Any

import numpy as np

from .physics_families import canonical_physics_name

READ_WHEN_KEY = "read_when"
READ_WHEN_FIELDS_KEY = "read_when_fields"
REQUIRED_WHEN_KEY = "required_when"
REQUIRED_WHEN_FIELDS_KEY = "required_when_fields"

# Switch paths, in the rule-footprint vocabulary.
STORAGE_HEAT = "model.physics.storage_heat"
NET_RADIATION = "model.physics.net_radiation"
EHC_SURFACE_COUPLING = "model.physics.ehc_surface_coupling"
STEBBS_ENABLED = "model.physics.stebbs.enabled"
SNOW_USE = "model.physics.snow_use"
SOIL_MOISTURE = "model.physics.soil_moisture"
EMISSIONS = "model.physics.emissions"
WATER_USE = "model.physics.water_use"
ROUGHNESS_LENGTH_MOMENTUM = "model.physics.roughness_length_momentum"
ROUGHNESS_SUBLAYER = "model.physics.roughness_sublayer"

# Net radiation methods that run SPARTACUS (codes above 1000).
SPARTACUS_NET_RADIATION = ("ldown_ss_observed", "ldown_ss_cloud", "ldown_ss_air")


def emissions_family(*families: int) -> tuple[str, ...]:
    """Names of the emissions methods whose code is in one of *families* (code // 10).

    Family 1 is the rectangular-hyperbola biogenic CO2 methods (11-16), 2 and
    3 the local and general Bellucco methods, 4 the conductance methods.
    Taken from the switch's own name table, so a code added there is included.
    """
    names = []
    for code in range(10, 100):
        name = canonical_physics_name("emissions", code)
        if name is not None and code // 10 in families:
            names.append(name)
    return tuple(names)


NON_WATER_SURFACES = ("paved", "bldgs", "evetr", "dectr", "grass", "bsoil")
IRRIGATION_WEEKDAYS = (
    "monday",
    "tuesday",
    "wednesday",
    "thursday",
    "friday",
    "saturday",
    "sunday",
)


def land_cover_sfr(surface: str) -> str:
    """Return the path of one land-cover fraction of the field's own site."""
    return f"sites.*.properties.land_cover.{surface}.sfr"


def f32(value: float) -> float:
    """Return *value* rounded to single precision, as the model kernel holds it.

    Thresholds the engine compares in single precision are declared through
    this helper so the stored number is the one actually compared.
    """
    return float(np.float32(value))


def is_in(path: str, *values: Any) -> dict[str, Any]:
    """Atom: the value at *path* is one of *values*."""
    return {"path": path, "in": list(values)}


def not_in(path: str, *values: Any) -> dict[str, Any]:
    """Atom: the value at *path* is none of *values*."""
    return {"path": path, "not_in": list(values)}


def gt(path: str | list[str] | tuple[str, ...], threshold: float) -> dict[str, Any]:
    """Atom: the value at *path* (or the sum over several paths) exceeds *threshold*."""
    if isinstance(path, str):
        return {"path": path, "gt": threshold}
    return {"sum": list(path), "gt": threshold}


def lt(path: str | list[str] | tuple[str, ...], threshold: float) -> dict[str, Any]:
    """Atom: the value at *path* (or the sum over several paths) is below *threshold*."""
    if isinstance(path, str):
        return {"path": path, "lt": threshold}
    return {"sum": list(path), "lt": threshold}


def read_when(*conjunctions: dict[str, Any] | list[dict[str, Any]]) -> dict[str, Any]:
    """Build a ``read_when`` value from conjunctions (an atom or a list of atoms each)."""
    return {"any_of": [[c] if isinstance(c, dict) else list(c) for c in conjunctions]}


def always() -> dict[str, Any]:
    """Return a fresh always-read declaration."""
    return {"any_of": [[]]}


def never() -> dict[str, Any]:
    """Return a fresh never-read declaration."""
    return {"any_of": []}


def surface_present() -> dict[str, Any]:
    """Read condition of a land-cover surface's own inputs: the surface is present.

    Written on every field that redefines the same input in a subclass, so
    each concrete field in the exported schema carries it.
    """
    return read_when(gt(".sfr", 0.0))


def _short_path(path: str) -> str:
    for prefix in ("model.physics.", "sites.*.properties.", "sites.*."):
        if path.startswith(prefix):
            return path[len(prefix) :]
    return path.lstrip(".")


def _describe_atom(atom: dict[str, Any]) -> str:
    subject = (
        " + ".join(_short_path(p) for p in atom["sum"])
        if "sum" in atom
        else _short_path(atom["path"])
    )
    for key, word in (("in", "is"), ("not_in", "is not")):
        if key in atom:
            values = " or ".join(
                str(v).lower()
                if isinstance(v, bool)
                else f"{v:g}"
                if isinstance(v, float)
                else str(v)
                for v in atom[key]
            )
            return f"{subject} {word} {values}"
    key = "gt" if "gt" in atom else "lt"
    return f"{subject} {'>' if key == 'gt' else '<'} {_exact_number(atom[key])}"


def _exact_number(value: float) -> str:
    """Return *value* as written, or to every digit it needs to round-trip.

    A threshold held in single precision (``f32(0.005)``) is printed as the
    number actually compared, so a boundary value reads the way it behaves.
    """
    value = float(value)
    return str(int(value)) if value.is_integer() else repr(value)


def describe_read_when(declaration: dict[str, Any]) -> str:
    """Return a ``read_when`` value as one line of text, for documentation.

    Thresholds are printed exactly: a whole number in full, any other value
    to every digit it needs to round-trip. A bound held in single precision
    is printed as the number compared (``float32(0.68)`` prints as
    ``0.6800000071525574``), so the text answers as the declaration does,
    including exactly at a bound.
    """
    conjunctions = declaration.get("any_of", [])
    if not conjunctions:
        return "never"
    if any(not conj for conj in conjunctions):
        return "always"
    parts = [" and ".join(_describe_atom(a) for a in conj) for conj in conjunctions]
    if len(parts) == 1:
        return parts[0]
    return "; or ".join(f"({p})" if " and " in p else p for p in parts)
