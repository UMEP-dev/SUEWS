"""Declare what a field provides to (``provides_to`` on the data model).

``read_when`` says when a field is read. ``provides_to`` says what reads it: a
process of the model (see "The processes" below). The activation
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
lists. A plain name denotes the field itself, even on a block. Published names
are independent of the graph and live in PUBLISHED_NAMES.

Which declaration holds
-----------------------
The nearest one replaces the others. Use replacing(entries, goes_into("name"))
to acknowledge each lost consumer and its kind. All entries are resolved.

1. ``provides_to_fields`` on the field that holds the model, for one field of it at
   this position: ``{"provides_to_fields": {"snowdens": [entry, ...]}}``;
2. ``provides_to`` on the field itself;
3. ``provides_to`` on its class (``model_config``), for all its fields;
4. the same three on the field that holds the model, and so on upwards. Plain names
   say something about that field alone and are not handed down.

In ``when``, a path that starts with ``.`` is relative to the class that the
declaration is about (the held one for ``provides_to_fields``). ``{surface}`` stands
for the surface that the place belongs to, such as ``dectr``, in the land cover and in
the starting states; ``read_when.own_surface_present`` asks for its area.

Not declared here
-----------------
- What an option or an area switches on. The conditions of the processes and of the
  entries name it, and the graph takes it from there.
- An input of a calculation in ``value_uses``: that declaration names it.

The processes
-------------
A process is a part of the model that a modeller would name and that takes values
from the configuration: OHM storage heat, snow melt, the daily leaf area update,
the reading of the starting values. It either always runs, or an option starts it.
Each is written once, as a ``Process``, in ``core.model``:

``@owns(Process(...), ...)`` on the option class of a scheme
    The processes that its options start. One that several schemes start stands
    beside the scheme it is named after, and the others only name it.
``@starts(OBSERVED=[], EHC=["storage_heat.ehc", ...])`` on the same class
    What runs with each option, by the name of the option in the class. Every option
    has an entry; one that starts nothing has an empty list. On a class that holds
    a true/false switch, the name is that of the field, and the list is what *true*
    starts: ``@starts(enabled=["stebbs", ...])``.
``@always_runs(Process(...), ...)`` on ``ModelPhysics``
    The processes that no option starts.

Nobody writes when a process runs. ``validation.provisions`` works it out and refuses
what does not fit together:

- with any of the options that start it, in one scheme or in several;
- only where the process that its name makes it a part of runs, so
  ``storage_heat.ehc.implicit`` needs ``storage_heat.ehc`` and nobody says so again;
- and with the tests in ``also_needs``, for a process that takes several switches
  together. They ask about other switches only.

An area is no reason for a process to run. It says which values matter, so it belongs
on the fields: ``goes_into("snow.removal", when=...)``.

Names go from the general to the particular (``storage_heat.ohm``). A field names the
most particular process that takes it. Some options also name processes in the
documentation (``storage_heat``, ``energy_balance``, ...); those names stay valid. A
name of two words must not look like a problem code of the validator
(``validation.problem_codes``), which users see in reports: ``stebbs.ventilation``
does, ``stebbs.services.ventilation`` does not. A test refuses such a name.

To add a process: is it a step that a modeller would name, and do some fields belong
to it and to no other process here? A narrower condition alone is no reason for a new
one: write ``when`` on the entry of the field.
"""

from __future__ import annotations

from collections.abc import Callable, Iterable, Mapping
from dataclasses import dataclass, field
from typing import Any

from .read_when import always

__all__ = [
    "OUTPUT_PREFIX",
    "PROVIDES_TO_FIELDS_KEY",
    "PROVIDES_TO_KEY",
    "PUBLISHED_NAMES",
    "Process",
    "always_runs",
    "demanded_for",
    "goes_into",
    "nothing",
    "outputs",
    "owns",
    "replacing",
    "starts",
    "without_graph_entries",
]

PROVIDES_TO_KEY = "provides_to"
PROVIDES_TO_FIELDS_KEY = "provides_to_fields"
#: Start of the name of an output variable among the things a process feeds.
OUTPUT_PREFIX = "output."


def goes_into(
    process: str,
    when: Mapping[str, Any] | None = None,
) -> dict[str, Any]:
    """Entry: the value goes into a result of *process*.

    Parameters
    ----------
    process : str
        Name of the ``Process``.
    when : mapping, optional
        Condition (``read_when``) that narrows the one of the process.
    """
    entry: dict[str, Any] = {"process": process, "kind": "value"}
    if when is not None:
        entry["when"] = dict(when)
    return entry


def demanded_for(process: str, when: Mapping[str, Any] | None = None) -> dict[str, Any]:
    """Entry: *process* stops the run without the value, but does not use it."""
    return goes_into(process, when) | {"kind": "demand"}


def nothing(reason: str) -> list[dict[str, Any]]:
    """Declare that nothing takes the value, for *reason*."""
    return [{"nothing": reason}]


def replacing(entries: list[dict], *removed: Mapping[str, Any]) -> list[dict]:
    """Name the process and kind of each consumer displaced by *entries*."""
    return [{"replaces": list(removed)}, *entries]


# These relationships are part of the published schema and field reference.
PUBLISHED_NAMES = {
    "StebbsPhysics.enabled": ["stebbs.capacitance"],
    "ModelPhysics.net_radiation": ["storage_heat"],
    "ModelPhysics.emissions": ["ohm_inc_qf", "energy_balance"],
    "ModelPhysics.storage_heat": ["energy_balance"],
    "ModelPhysics.ohm_inc_qf": ["storage_heat"],
    "ModelPhysics.roughness_length_momentum": ["roughness_length_heat", "stability"],
    "ModelPhysics.roughness_length_heat": ["stability"],
    "ModelPhysics.stability": [
        "roughness_length_momentum",
        "roughness_length_heat",
        "roughness_sublayer",
    ],
    "ModelPhysics.roughness_sublayer": ["roughness_sublayer_level"],
    "ModelPhysics.roughness_sublayer_level": ["surface_conductance"],
    "ModelPhysics.snow_use": [
        "net_radiation",
        "storage_heat",
        "roughness_sublayer_level",
    ],
    "ModelPhysics.stebbs": ["stebbs.capacitance"],
}


def without_graph_entries(extra: dict[str, Any], owner: type, field_name: str) -> None:
    """Expose only published relationships in the schema and field reference."""
    extra.pop(PROVIDES_TO_FIELDS_KEY, None)
    extra.pop(PROVIDES_TO_KEY, None)
    names = PUBLISHED_NAMES.get(f"{owner.__name__}.{field_name}")
    if names:
        extra[PROVIDES_TO_KEY] = names.copy()


@dataclass(frozen=True)
class Process:
    """A named part of the model.

    Attributes
    ----------
    name : str
        Lower-case, dotted, from the general to the particular.
    title : str
        What it does, in a few words.
    at : tuple of str
        Where the model does it, as ``path:symbol``, the main place first. The
        symbol is a routine, function or class of that file.
    feeds : tuple of str
        Processes and output variables (``output.SUEWS.QH``) that take its result.
        Empty where the result stays with it: a reader, a writer, a message.
    runs_when : mapping
        Condition under which it runs, in the form of ``read_when`` with full
        paths. Worked out from the options; not to be written.
    parent : str, optional
        Nearest enclosing process, resolved after collection.
    also_needs : tuple of mapping
        Tests on further switches that must all hold, beside the option that
        starts it: ``is_in(SNOW_USE, "disabled")``.
    """

    name: str
    title: str
    at: tuple[str, ...]
    feeds: tuple[str, ...]
    runs_when: Mapping[str, Any] = field(default_factory=always)
    also_needs: tuple[Mapping[str, Any], ...] = ()
    parent: str | None = None


def outputs(group: str, *names: str) -> tuple[str, ...]:
    """Return the output variables *names* as things that a process feeds."""
    if not group or not names or not all(names):
        raise ValueError("outputs needs a group and at least one variable name")
    return tuple(f"{OUTPUT_PREFIX}{group}.{name}" for name in names)


def owns(*processes: Process) -> Callable[[type], type]:
    """Declare *processes* beside the scheme that starts them."""
    return _with("_owns", processes)


def starts(**options: Iterable[str]) -> Callable[[type], type]:
    """Declare, for each option of a scheme, the names of the processes it starts."""
    return _with("_starts", options)


def always_runs(*processes: Process) -> Callable[[type], type]:
    """Declare the *processes* that no option starts."""
    return _with("_always_runs", processes)


def _with(name: str, value: Any) -> Callable[[type], type]:
    """Attach *value* to a class, where neither its fields nor its schema show it."""

    def declare(cls: type) -> type:
        if name in vars(cls):
            raise ValueError(f"{cls.__name__}: @{name[1:]} declared twice")
        setattr(cls, name, value)
        return cls

    return declare
