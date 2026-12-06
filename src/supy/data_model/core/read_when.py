"""Read conditions declared on the YAML data model (``read_when``).

A field of the data model is not always read. Whether it is depends on model
switches (``model.physics.storage_heat``, ``model.physics.stebbs.enabled``) and,
for a few fields, on site data (land-cover fractions, irrigation day flags).
That condition is stated here, as plain data in each field's
``json_schema_extra``, beside the field's unit and description, so there is one
statement of it and no separate graph to maintain (gh#2672). The validator's
activation graph is compiled from these declarations by
``supy.data_model.validation.read_conditions``; it is never stored.

What "read" means at this step: a field is *read* when the validator's
in-memory engine treats it as active (``validation/engine.py``,
``_is_live_model_field_inactive`` and ``_is_live_model_entirely_inactive``).
The declarations mirror those predicates and a test holds them equal. They do
not yet state what the model kernel reads; checking them against the kernel is
a later step.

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

READ_WHEN_KEY = "read_when"
READ_WHEN_FIELDS_KEY = "read_when_fields"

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
