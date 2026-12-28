"""Declare what a field provides to (``provides_to`` on the data model).

``read_when`` says when a field is read. ``provides_to`` says what reads it: a
process of the model, named in the registry ``core.processes``. The activation
graph (``validation.read_conditions``) compiles the declarations, follows them in
both directions and derives from them when each field is read. The shipped
``read_when`` stays in charge; the derived condition is compared with it.

Stored form (plain data in ``json_schema_extra``)::

    {"provides_to": [entry, ...]}

An entry is made with a helper below:

``goes_into("snow.melt")``
    The value goes into a result of the process, whenever the process runs.
``goes_into("snow.removal", when=read_when(gt(".sfr", 0.0)))``
    Only part of the process takes the value. ``when`` is written with the
    vocabulary of ``read_when`` and is added to the condition of the process.
``demanded_for("input.starting_values", when=...)``
    The run stops without the value, although no process uses it there.
``nothing("why")``
    Nothing takes the value. It is the whole list: ``"provides_to": nothing(...)``.

A field without any declaration is an omission, which ``ActivationGraph.undeclared``
lists. A plain name (``"storage_heat"``) means the same as ``goes_into(name,
documented=True)``: the documentation and the JSON schema print the name. They
print nothing of the other entries.

Which declaration holds
-----------------------
The nearest one, and it replaces the others:

1. ``provides_to_fields`` on the field that holds the model, for one field of it at
   this position: ``{"provides_to_fields": {"snowdens": [entry, ...]}}``;
2. ``provides_to`` on the field itself;
3. ``provides_to`` on its class (``model_config``), for all its fields;
4. the same three on the field that holds the model, and so on upwards. Names that
   are printed say something about that field alone and are not handed down.

In ``when``, a path that starts with ``.`` is relative to the class that the
declaration is about (the held one for ``provides_to_fields``). ``{surface}`` stands
for the surface that the place belongs to, such as ``dectr``, in the land cover and in
the starting states; ``read_when.own_surface_present`` asks for its area.

Not declared here
-----------------
- What an option or an area switches on. The conditions of the processes and of the
  entries name it, and the graph takes it from there.
- An input of a calculation in ``value_uses``: that declaration names it.
"""

from __future__ import annotations

from collections.abc import Iterable, Mapping
from typing import Any

__all__ = [
    "PROVIDES_TO_FIELDS_KEY",
    "PROVIDES_TO_KEY",
    "demanded_for",
    "documented_names",
    "goes_into",
    "nothing",
    "without_graph_entries",
]

PROVIDES_TO_KEY = "provides_to"
PROVIDES_TO_FIELDS_KEY = "provides_to_fields"


def goes_into(
    process: str,
    when: Mapping[str, Any] | None = None,
    *,
    directly: bool = False,
    documented: bool = False,
) -> dict[str, Any]:
    """Entry: the value goes into a result of *process*.

    Parameters
    ----------
    process : str
        Name in ``core.processes``.
    when : mapping, optional
        Condition (``read_when``) that narrows the one of the process.
    directly : bool
        The process takes the value itself, beside a calculation of
        ``value_uses`` through which the value reaches the same process.
    documented : bool
        Print the name in the documentation and the JSON schema.
    """
    entry: dict[str, Any] = {"process": process, "kind": "value"}
    if when is not None:
        entry["when"] = dict(when)
    if directly:
        entry["directly"] = True
    if documented:
        entry["documented"] = True
    return entry


def demanded_for(process: str, when: Mapping[str, Any] | None = None) -> dict[str, Any]:
    """Entry: *process* stops the run without the value, but does not use it."""
    return goes_into(process, when) | {"kind": "demand"}


def nothing(reason: str) -> list[dict[str, Any]]:
    """Declare that nothing takes the value, for *reason*."""
    return [{"nothing": reason}]


def documented_names(entries: Iterable[str | Mapping[str, Any]]) -> list[str]:
    """Return the names among *entries* that the documentation prints."""
    return [
        entry if isinstance(entry, str) else entry["process"]
        for entry in entries
        if isinstance(entry, str) or entry.get("documented")
    ]


def without_graph_entries(extra: dict[str, Any]) -> None:
    """Leave in the metadata *extra* only what the documentation prints."""
    extra.pop(PROVIDES_TO_FIELDS_KEY, None)
    if PROVIDES_TO_KEY in extra:
        extra[PROVIDES_TO_KEY] = documented_names(extra[PROVIDES_TO_KEY])
        if not extra[PROVIDES_TO_KEY]:
            del extra[PROVIDES_TO_KEY]
