"""One ledger of YAML field names, keyed by the schema version lineage (#2690).

Every YAML field addition, rename, public alias, accepted spelling,
flat-to-nested fold and retirement is recorded once, as a dated :class:`Event`, in the inventory
``field_names.tsv`` beside this module. ``at`` is a key of
:data:`~supy.data_model.configuration.version.SCHEMA_VERSIONS`; the lineage
order of that mapping, then the row order of the inventory, orders the events.
The ``2026.5.devN`` cycle was collapsed into ``2026.5`` at release, so every
event from that cycle carries ``at="2026.5"`` and keeps its relative order by
row position (rows follow the schema history point by point). A release that
collapses a later cycle must relabel these rows too.

The inventory is built from the repository's own history.
``scripts/data_model/harvest_field_names.py`` harvests the rename tables
through git history, the keys the converter moves as code, the data-model
classes at every release and schema version, and the sample configurations,
and proposes the events that history implies. Each row cites its source:
``schema <point>`` for a proposal, otherwise the harvested table pair or
converter code it rests on. ``test/unit/test_field_names.py`` checks that the
rows are the proposals apart from a named list of settled cases, and that
every spelling the harvest found is recorded or excluded by name. The harvest
is how the rows were found, not a claim that history holds nothing it missed.

A document must spell each field one way (Ting Sun, 6 Dec 2026).
:func:`find_spelling_clashes` is the one check: it groups each model node's
keys by the field they name over the whole lineage, and a route refuses a
document it finds anything in (:class:`SpellingClashError`).

The YAML converter (``upgrade_yaml`` in ``util/converter/yaml_upgrade.py``)
is the ledger's first reader. It runs the check once on the document as read,
before any version step; after its version steps (which still read their own
tables), it calls :func:`rename_to_today`, which names each key by the same
field identity the check uses (folds included) and moves every old spelling
left in place to its name today, never overwriting or dropping a second
spelling and leaving any spelling whose way to today crosses a guarded
event (:func:`guarded_spellings`) to handler code. The loader,
the key pre-check (``validation/pipeline/phase_a.py``),
``physics_families.py`` and the bridge column maps still read their own
tables until later steps of #2690. This module imports nothing from them.

Event kinds
-----------
``add``
    The field first appears at ``at``, spelled ``new``; ``old`` is ``None``.
    Upgrading past ``at`` changes nothing in a document. Every field that the
    first point of the schema history (the 2025.10.15 release) lacks is
    added, renamed, aliased or folded into being by an event.
``rename``
    The field's name changes at ``at``; upgrading a document past ``at``
    applies it.
``alias``
    A public spelling for an attribute that keeps its internal name
    (``snow`` -> ``snow_use``); also accepted in current-version documents.
``accept``
    Another spelling a reader takes for a field without it ever being the
    field's name in a schema (the PascalCase bridge column names of the
    STEBBS controls added at 2026.6.dev4, which the loader takes; the old
    label keys ``version`` and ``config_version``, which the converter reads
    as ``schema_version``). It ranks as a legacy spelling, and upgrading a
    document past ``at`` writes it as ``new``.
``fold``
    A flat key moves under a nested block; ``new`` is the dotted path inside
    the owner (``capacitance`` -> ``stebbs.capacitance``).
``retire``
    The field is dropped; ``reason`` says why and ``new`` is ``None``.

The kind and the version decide who acts on an event; no event carries a
per-reader switch. The readers that do not read this ledger yet do not all
follow that rule (the loader takes some old spellings and not others,
``BuildingLayer`` reuses the surface table); this module makes no claim that
its views equal them. Each difference is settled when that reader switches
to the views.

``owner`` is the Pydantic model class the name lives in. ``guard`` names a
value-dependent migration check that stays as handler code in
``util/converter/yaml_upgrade.py``; the key mapping itself is recorded here.

Every field has an explicit origin: the 2025.10.15 release, or the event that
creates it. A spelling first seen as an event's ``new`` (or as a public alias)
did not exist before that event; a spelling an event changes, with no event
creating it, has named its field since the lineage root. That holds for a
class that itself arrived after the root too: before the class existed, the
replay still treats its origin spellings as names, and a field that arrives
with its class has no event at all (``ForcingControl.file``, which the
``forcing_file`` fold creates), so :func:`rank` calls it unknown. No reader
asks about such fields yet; the first one that does settles them.

``owner`` also covers the model classes that inherit from it: the views of
``GrassProperties`` include the ``SurfaceProperties`` events. A class that
reuses another's names without inheriting them gets events of its own
(``BuildingLayer``).

Scope
-----
Recorded: additions, renames, public aliases, folds and retirements of YAML
field names inside the model tree, from the lineage root to the current
schema, each with the schema version whose handler or release introduced it.
Every spelling the harvest finds (in the history of the rename tables of
``field_renames``, ``physics_families``, ``df_column_renames``, the key
pre-check (``validation/pipeline/phase_a.py``) and ``yaml_upgrade``, in the keys the converter moves as code, in
the data-model classes and in the sample configurations) is either recorded
here or named by ``test/unit/test_field_names.py`` as out of scope. Not
recorded:

- Fortran-internal TYPE member renames (``FORTRAN_INTERNAL_RENAMES``); they
  never reach the YAML surface.
- The spellings the Fortran/Rust bridge keys state on (legacy column names
  such as ``cpanohm``); they belong with the bridge consumer, not here.
- Changes to accepted *values* (selector strings such as the retired
  ``frontal_area_index`` synonyms at ``2026.6.dev14``, profile key forms);
  those stay in the handlers.
- Nested physics-family input forms (``storage_heat.ohm.include_qf``); they
  are value forms read by ``physics_families``.
- Fields still accepted but ignored ahead of removal (``gdd_full``,
  ``sdd_full``, ``lai_type`` at ``2026.6.dev23``); they get a ``retire`` when
  a schema drops them.
"""

from dataclasses import dataclass, replace
from functools import cache, lru_cache
from importlib import import_module, resources
from importlib.resources.abc import Traversable
import typing

from pydantic import BaseModel

from ..configuration.version import CURRENT_SCHEMA_VERSION, SCHEMA_VERSIONS

KINDS: tuple[str, ...] = ("add", "rename", "alias", "accept", "fold", "retire")
_VALUE_WRAPPERS = "supy.data_model.core.type"  # RefValue and friends

# ``rank`` components. A nested spelling outranks a flat one; within a shape a
# public alias outranks the current name, which outranks a legacy spelling.
# ``10 * shape + role`` reproduces the hand scores nested +10, public 3,
# current 2, legacy 1.
SHAPE_FLAT = 0
SHAPE_NESTED = 1
ROLE_UNKNOWN = 0
ROLE_LEGACY = 1
ROLE_CURRENT = 2
ROLE_PUBLIC = 3


class LedgerError(ValueError):
    """Raised when the events contradict each other."""


@dataclass(frozen=True)
class Event:
    """One dated change to a YAML field name.

    Parameters
    ----------
    owner : str
        Pydantic model class the name lives in, e.g. ``"ModelPhysics"``.
    at : str
        Key of ``SCHEMA_VERSIONS`` at which the change takes effect.
    kind : str
        One of ``add``, ``rename``, ``alias``, ``fold``, ``retire``.
    old : str or None
        Spelling before the change (the public spelling for ``alias``);
        ``None`` for ``add``.
    new : str or None
        Spelling after the change (the internal name for ``alias``, a dotted
        path for ``fold``); ``None`` for ``retire``.
    guard : str or None
        Name of a value-dependent migration check kept as handler code.
    reason : str or None
        Why the field was dropped; required for ``retire``.
    ref : str or None
        Issue or pull request, when the repository records one.
    """

    owner: str
    at: str
    kind: str
    old: str | None
    new: str | None
    guard: str | None = None
    reason: str | None = None
    ref: str | None = None

    def __post_init__(self) -> None:
        """Reject an event whose fields do not fit its kind."""
        if self.kind not in KINDS:
            raise LedgerError(f"{self}: kind must be one of {KINDS}")
        if self.kind == "add":
            if self.old is not None or not self.new or "." in self.new:
                raise LedgerError(f"{self}: an add has no old name and a flat new one")
            return
        if not self.old:
            raise LedgerError(f"{self}: needs an old name")
        if self.kind == "retire":
            if self.new is not None or not self.reason:
                raise LedgerError(
                    f"{self}: a retire has no new name and needs a reason"
                )
            return
        if not self.new or self.new == self.old:
            raise LedgerError(f"{self}: needs a new name that differs from old")
        if (self.kind == "fold") != ("." in self.new):
            raise LedgerError(f"{self}: only a fold targets a dotted nested path")


_COLUMNS = (
    "owner",
    "at",
    "kind",
    "old",
    "new",
    "guard",
    "reason",
    "ref",
    "source",
    "note",
)


def _load(path: Traversable) -> tuple[Event, ...]:
    """Read the ledger rows from the tab-separated inventory at *path*.

    ``source`` (the evidence each row rests on) and ``note`` are kept in the
    file for readers and the coverage tests; an event carries the rest.
    """
    rows = path.read_text(encoding="utf-8").splitlines()
    if tuple(rows[0].split("\t")) != _COLUMNS:
        raise LedgerError(f"{path.name}: header must be {_COLUMNS}")
    events = []
    for number, row in enumerate(rows[1:], start=2):
        cells = row.split("\t")
        if len(cells) != len(_COLUMNS):
            raise LedgerError(f"{path.name}:{number}: expected {len(_COLUMNS)} columns")
        record = dict(zip(_COLUMNS, cells))
        if not record["source"]:
            raise LedgerError(f"{path.name}:{number}: every row cites its source")
        events.append(
            Event(
                record["owner"],
                record["at"],
                record["kind"],
                record["old"] or None,
                record["new"] or None,
                guard=record["guard"] or None,
                reason=record["reason"] or None,
                ref=record["ref"] or None,
            )
        )
    return tuple(events)


INVENTORY = resources.files(__package__) / "field_names.tsv"
EVENTS: tuple[Event, ...] = _load(INVENTORY)

_LINEAGE: tuple[str, ...] = tuple(SCHEMA_VERSIONS)


def _index(version: str) -> int:
    """Return the lineage position of *version*."""
    try:
        return _LINEAGE.index(version)
    except ValueError:
        raise LedgerError(f"unknown schema version {version!r}") from None


def precedes(v_from: str, v_to: str) -> bool:
    """Return whether *v_from* comes before *v_to*; ``False`` for an unknown label."""
    if v_from not in _LINEAGE or v_to not in _LINEAGE:
        return False
    return _index(v_from) < _index(v_to)


@lru_cache(maxsize=1)
def _ordered() -> tuple[Event, ...]:
    """Return the events in lineage order, keeping list order within a version."""
    return tuple(sorted(EVENTS, key=lambda event: _index(event.at)))


@cache
def _model_classes() -> dict[str, type]:
    """Map each data-model class name to its class, for inherited owners.

    The classes are found by walking the model tree from ``SUEWSConfig`` (the
    classes its fields hold, at any depth, and their data-model bases), not by
    scanning ``BaseModel`` subclasses: other code may create same-named
    subclasses at run time, and the answer must not depend on what ran
    before. Imported lazily: the data-model modules may come to read this
    ledger, so importing them at module level would make an import cycle.
    """
    root = import_module(".config", __package__).SUEWSConfig
    found: dict[str, type] = {}
    pending = [root]
    while pending:
        cls = pending.pop()
        for base in cls.__mro__:
            if not (
                isinstance(base, type)
                and issubclass(base, BaseModel)
                and base.__module__.startswith("supy.data_model.")
            ):
                continue
            known = found.setdefault(base.__name__, base)
            if known is not base:
                raise LedgerError(
                    f"model class name {base.__name__!r} is not unique: "
                    f"{known.__module__} and {base.__module__}"
                )
        for field in cls.model_fields.values():
            for held, _ in _held_models(field.annotation):
                if found.get(held.__name__) is not held:
                    pending.append(held)
    return found


@cache
def _scope(owner: str) -> frozenset[str]:
    """Return *owner* and every base class of it that owns events.

    A model class accepts the names its base classes accept (``GrassProperties``
    inherits the ``SurfaceProperties`` renames), so the views of an owner
    replay the events of its bases too. An owner that is not a data-model
    class (a test fixture) stands alone.
    """
    cls = _model_classes().get(owner)
    if cls is None:
        return frozenset({owner})
    recorded = {event.owner for event in EVENTS}
    return frozenset({owner} | {base.__name__ for base in cls.__mro__} & recorded)


@dataclass(frozen=True)
class _Replay:
    """The names in one owner after replaying its events up to a version."""

    names: dict[str, str | None]  # spelling -> name at version (None: retired)
    fields: dict[str, int]  # spelling -> field identity
    public: frozenset[str]  # live public alias spellings
    reasons: dict[str, str]  # retired spelling -> reason


def _live(names: dict[str, str | None], spelling: str) -> bool:
    return names.get(spelling, spelling) == spelling


def _origins(
    events: tuple[Event, ...], scope: frozenset[str], *, folds: bool
) -> tuple[str, ...]:
    """Return the spellings that name a field from the lineage root.

    A field's origin is explicit: either an ``add`` dates it, or its earliest
    recorded spelling has named it since the lineage root. That earliest
    spelling is the ``old`` of the first event to change the field (the
    internal name, for a field whose first event is an alias). A spelling first
    seen as an event's ``new`` or as a public alias is not an origin.
    """
    seen: set[str] = set()
    origins: list[str] = []
    for event in events:
        if event.owner not in scope or (event.kind == "fold" and not folds):
            continue
        if event.kind == "add":
            seen.add(event.new)
            continue
        first = event.new if event.kind in {"alias", "accept"} else event.old
        if first not in seen:
            origins.append(first)
        seen.update(spelling for spelling in (event.old, event.new) if spelling)
    return tuple(origins)


def _replay_events(
    events: tuple[Event, ...], owner: str, version: str, *, folds: bool
) -> _Replay:
    """Replay *events* of *owner* up to *version*, checking they agree.

    Raises
    ------
    LedgerError
        If an event changes a spelling that no longer names a field, or gives
        a field a spelling that already names another field.
    """
    stop = _index(version)
    scope = _scope(owner)
    names: dict[str, str | None] = {}
    fields: dict[str, int] = {}
    for spelling in _origins(events, scope, folds=folds):
        names[spelling] = spelling
        fields[spelling] = len(fields)
    public: set[str] = set()
    reasons: dict[str, str] = {}
    for event in events:
        if event.owner not in scope or _index(event.at) > stop:
            continue
        if event.kind == "fold" and not folds:
            continue
        if event.kind == "add":
            if event.new in names:
                raise LedgerError(f"{event}: {event.new!r} already names a field")
            names[event.new] = event.new
            fields[event.new] = len(fields)
            continue
        if event.kind in {"alias", "accept"}:
            if not _live(names, event.new) or event.old in names:
                raise LedgerError(f"{event}: {event.kind} clashes with a spelling")
            names.setdefault(event.new, event.new)
            field = fields.setdefault(event.new, len(fields))
            names[event.old] = event.new
            fields[event.old] = field
            public.update([event.old] if event.kind == "alias" else [])
            continue
        if not _live(names, event.old):
            raise LedgerError(f"{event}: {event.old!r} no longer names a field")
        field = fields.setdefault(event.old, len(fields))
        if event.kind == "retire":
            for spelling, name in names.items():
                if name == event.old:
                    names[spelling] = None
                    reasons[spelling] = event.reason
            names[event.old] = None
            reasons[event.old] = event.reason
            continue
        held = names.get(event.new, event.old)
        if held != event.old:
            raise LedgerError(f"{event}: {event.new!r} already names another field")
        for spelling, name in names.items():
            if name == event.old:
                names[spelling] = event.new
        names[event.old] = event.new
        names[event.new] = event.new
        fields[event.new] = field
        public.discard(event.new)
    return _Replay(names, fields, frozenset(public), reasons)


@cache
def _replay(owner: str, version: str, folds: bool) -> _Replay:
    return _replay_events(_ordered(), owner, version, folds=folds)


def owners() -> tuple[str, ...]:
    """Return every owner the ledger records, sorted."""
    return tuple(sorted({event.owner for event in EVENTS}))


def renames_for(
    owner: str | None = None, version: str = CURRENT_SCHEMA_VERSION
) -> dict[str, str]:
    """Map every older or public spelling to its name at *version*.

    Renames and public aliases are followed; folds are not (see
    :func:`folds_for`), so a folded key maps to its flat name. Retired
    spellings are left out. With ``owner=None`` the owners are merged.

    Raises
    ------
    LedgerError
        If, when merging owners, one spelling maps to two names.
    """
    if owner is None:
        merged: dict[str, str] = {}
        for name in owners():
            for spelling, target in renames_for(name, version).items():
                if merged.setdefault(spelling, target) != target:
                    raise LedgerError(
                        f"{spelling!r} maps to {merged[spelling]!r} and {target!r}"
                    )
        return merged
    names = _replay(owner, version, False).names
    return {
        spelling: name
        for spelling, name in names.items()
        if name is not None and spelling != name
    }


@cache
def old_spellings(owner: str) -> dict[str, str]:
    """Map every older spelling of a field of *owner* to its name today.

    The view a reader renames by: the renames the ledger records for *owner*
    (and the classes it inherits from), followed to today's name, without
    the live public aliases, which the physics families fold first, and
    without retired spellings. It includes the spellings of fields that
    value-dependent handler code moves (``output_file``, the soil ``depth``;
    see :func:`guarded_spellings`), which a reader must not rename by key. A
    folded field maps to its flat name today
    (``rcmethod`` -> ``capacitance``); the fold that moves it into its block
    is handler code.
    """
    public = _replay(owner, CURRENT_SCHEMA_VERSION, False).public
    return {
        spelling: name
        for spelling, name in renames_for(owner).items()
        if spelling not in public
    }


@cache
def guarded_spellings(owner: str) -> frozenset[str]:
    """Return the spellings of *owner* whose way to today's name crosses a guard.

    A ``rename`` or ``fold`` recorded with a ``guard`` changes the value as
    well as the key (``output_file`` as a string, the soil ``depth``
    contract, the STEBBS master toggle, the setpoint profile split), so only
    its handler code may move it. A spelling is guarded when following its
    events from that spelling to today's name (renames, folds, accepted and
    public spellings, in ledger order) meets such an event: ``smdmethod``
    reaches ``soil_moisture`` through the guarded
    ``soil_moisture_deficit`` rename. :func:`rename_to_today` leaves these
    spellings as written, whatever the document's label.
    """
    scope = _scope(owner)
    found = set()
    for spelling in _replay(owner, _LINEAGE[-1], True).names:
        current = spelling
        for event in _ordered():
            if event.owner not in scope or event.old != current:
                continue
            if event.kind in {"rename", "fold"} and event.guard:
                found.add(spelling)
                break
            if event.kind != "retire":
                current = event.new
    return frozenset(found)


def folds_for(owner: str, version: str = CURRENT_SCHEMA_VERSION) -> dict[str, str]:
    """Map every spelling of a folded field to its nested path at *version*."""
    names = _replay(owner, version, True).names
    return {
        spelling: name
        for spelling, name in names.items()
        if name is not None and spelling != name and "." in name
    }


def retired(owner: str, version: str = CURRENT_SCHEMA_VERSION) -> dict[str, str]:
    """Map every spelling of a field retired by *version* to the reason."""
    return dict(_replay(owner, version, True).reasons)


def name_at(
    owner: str, spelling: str, version: str = CURRENT_SCHEMA_VERSION
) -> str | None:
    """Return the name *spelling* denotes at *version*, folds included.

    Returns ``None`` for a retired field. A spelling the ledger does not know
    is returned unchanged: the ledger records only names with a history.
    """
    return _replay(owner, version, True).names.get(spelling, spelling)


def step(v_from: str, v_to: str, owner: str | None = None) -> tuple[Event, ...]:
    """Return the events after *v_from* up to *v_to*, in the order they apply.

    The events are returned as recorded, not composed: replaying them one by
    one takes a *v_from* document to *v_to*. Composing a chain straight to its
    final spelling is not equivalent, because a field retired or folded later
    in the interval would become a rename without a valid target, and because
    when a document supplies two spellings of one field, which value survives
    depends on the order the steps run in. That choice belongs to the consumer
    applying the events. With *owner* the events of the owner and of the
    model classes it inherits from are returned.
    """
    start, stop = _index(v_from), _index(v_to)
    if start >= stop:
        raise LedgerError(f"{v_from!r} does not precede {v_to!r}")
    scope = None if owner is None else _scope(owner)
    return tuple(
        event
        for event in _ordered()
        if (scope is None or event.owner in scope) and start < _index(event.at) <= stop
    )


def _held_models(annotation: object) -> list[tuple[type, tuple[str, ...]]]:
    """Return the data-model classes *annotation* holds, with their list/dict hops."""
    found = []
    pending = [(annotation, ())]
    while pending:
        current, hops = pending.pop()
        origin = typing.get_origin(current)
        if isinstance(current, type) and issubclass(current, BaseModel):
            found.append((current, hops))
        elif origin in {list, tuple}:
            pending.extend(
                (arg, (*hops, "[]"))
                for arg in typing.get_args(current)
                if arg is not ...
            )
        elif origin is dict:
            pending.append((typing.get_args(current)[1], (*hops, "{}")))
        else:
            pending.extend((arg, hops) for arg in typing.get_args(current))
    return found


@cache
def containers() -> tuple[tuple[tuple[str, ...], str], ...]:
    """Return where each data-model class sits in a current YAML document.

    Each entry is ``(path, class name)``. A path is the tuple of keys from the
    document root, with ``"[]"`` for every item of a list and ``"{}"`` for
    every value of a mapping; it is generated from ``SUEWSConfig``, never
    written by hand. Value wrappers (``RefValue``) are not containers.
    """
    root = _model_classes()["SUEWSConfig"]
    found = []
    pending = [((), root)]
    while pending:
        path, cls = pending.pop()
        found.append((path, cls.__name__))
        for name, field in cls.model_fields.items():
            for held, hops in _held_models(field.annotation):
                if held.__module__ != _VALUE_WRAPPERS:
                    pending.append(((*path, name, *hops), held))
    return tuple(sorted(found))


def rank(
    owner: str, spelling: str, version: str = CURRENT_SCHEMA_VERSION
) -> tuple[int, int]:
    """Return ``(shape, role)`` for *spelling*; larger tuples are preferred.

    ``shape`` is :data:`SHAPE_NESTED` for a dotted path, else
    :data:`SHAPE_FLAT`. ``role`` is :data:`ROLE_PUBLIC` for a public alias,
    :data:`ROLE_CURRENT` for the name at *version*, :data:`ROLE_LEGACY` for an
    older accepted spelling and :data:`ROLE_UNKNOWN` for a retired spelling or
    one the ledger does not know.
    """
    replayed = _replay(owner, version, True)
    shape = SHAPE_NESTED if "." in spelling else SHAPE_FLAT
    name = replayed.names.get(spelling)
    if name is None:
        role = ROLE_UNKNOWN
    elif spelling in replayed.public:
        role = ROLE_PUBLIC
    elif name == spelling:
        role = ROLE_CURRENT
    else:
        role = ROLE_LEGACY
    return shape, role


def history(owner: str, spelling: str) -> tuple[Event, ...]:
    """Return, in lineage order, every event of the field *spelling* names."""
    fields = _replay(owner, _LINEAGE[-1], True).fields
    field = fields.get(spelling)
    if field is None:
        return ()
    return tuple(
        event
        for event in _ordered()
        if event.owner in _scope(owner)
        and fields.get(event.new if event.old is None else event.old) == field
    )


@dataclass(frozen=True)
class Spelling:
    """One spelling of a field found in a document, with its ledger role.

    The roles, in the order a clash lists them:

    - ``"public"``: the field's public alias, the spelling to keep;
    - ``"newer"``: the newest of the spellings found, the one to keep;
    - ``"current"``: the field's name today, beside its public alias;
    - ``"old"``: a spelling the ledger renamed or folded away earlier;
    - ``"accepted"``: a spelling the loader took without it ever being the
      field's name.

    ``changed_at`` is the schema version of the event that left an ``old`` or
    ``accepted`` spelling behind, else ``None``.
    """

    spelling: str
    role: str
    changed_at: str | None


@dataclass(frozen=True)
class SpellingClash:
    """Keys of one mapping that the ledger counts as spellings of one field.

    ``owner`` is the model class of the mapping and ``location`` where it
    sits in the document. ``field`` is the field's name today (for a retired
    field, the newest spelling found). ``spellings`` lists every spelling
    found, the one to keep first; when the ledger cannot rank one above the
    others, none has the role ``"public"`` or ``"newer"`` and nothing is
    proposed for removal.
    """

    owner: str
    field: str
    spellings: tuple[Spelling, ...]
    location: str = ""


def _leaving(owner: str, spelling: str) -> tuple[int, Event | None]:
    """Return the event that last left *spelling* behind, with its position.

    That is the last ``rename``, ``fold`` or ``accept`` whose old spelling is
    *spelling* (a field renamed away and back, like ``daylight_control``, left
    a spelling more than once). The field's name today, and the last name of
    a field retired later, were never left behind and sort after every other.
    """
    ordered = _ordered()
    if name_at(owner, spelling, _LINEAGE[-1]) == spelling:
        return len(ordered), None
    left = [
        event
        for event in history(owner, spelling)
        if event.old == spelling and event.kind in {"rename", "fold", "accept"}
    ]
    if not left:
        return len(ordered), None
    return ordered.index(left[-1]), left[-1]


def _preference(owner: str, spelling: str) -> tuple[int, int, int]:
    """Return how strongly the ledger prefers *spelling*; larger is preferred.

    First the approved rank (:func:`rank`: shape, then public over current
    over legacy), then how late the ledger left the spelling behind (the
    field's name today never was). Key order in a document never enters.
    """
    recorded = _as_recorded(owner, spelling)
    shape = SHAPE_NESTED if "." in spelling else SHAPE_FLAT
    _, role = rank(owner, recorded, _LINEAGE[-1])
    return shape, role, _leaving(owner, recorded)[0]


def _as_recorded(owner: str, spelling: str) -> str:
    """Return the ledger spelling behind *spelling* as a document writes it.

    Inside a block a fold moved fields into, a field may be written as one of
    its flat spellings (``stebbs.rc_method``), which the ledger records as
    ``rc_method``; any other spelling is recorded as written.
    """
    if "." not in spelling or spelling in _replay(owner, _LINEAGE[-1], True).fields:
        return spelling
    return spelling.split(".", 1)[1]


def spellings_by_age(
    owner: str, spellings: typing.Iterable[str]
) -> tuple[Spelling, ...]:
    """Describe *spellings* of one field of *owner*, the preferred first.

    The order and the roles are set by :func:`_preference`; spellings the
    ledger prefers equally keep their own roles, none marked as the one to
    keep, and are listed alphabetically.
    """
    scored = sorted(
        ((_preference(owner, spelling), spelling) for spelling in set(spellings)),
        key=lambda item: (tuple(-part for part in item[0]), item[1]),
    )
    decided = len(scored) < 2 or scored[0][0] != scored[1][0]
    described = []
    for index, (_, spelling) in enumerate(scored):
        recorded = _as_recorded(owner, spelling)
        _, role = rank(owner, recorded, _LINEAGE[-1])
        event = _leaving(owner, recorded)[1]
        if index == 0 and decided:
            kept = "public" if role == ROLE_PUBLIC else "newer"
            described.append(Spelling(spelling, kept, None))
        elif role == ROLE_PUBLIC:
            described.append(Spelling(spelling, "public", None))
        elif role == ROLE_CURRENT:
            described.append(Spelling(spelling, "current", None))
        elif event is None:
            described.append(Spelling(spelling, "old", None))
        else:
            kind = "accepted" if event.kind == "accept" else "old"
            described.append(Spelling(spelling, kind, event.at))
    return tuple(described)


def _describe_spelling(spelling: Spelling) -> str:
    at = f" at schema {spelling.changed_at}" if spelling.changed_at else ""
    described = {
        "public": "public name",
        "newer": "newer spelling",
        "current": "the field's internal name",
        "accepted": f"old spelling, accepted{at} but never the field's name",
        "old": f"old spelling, replaced{at}",
    }[spelling.role]
    return f"'{spelling.spelling}' ({described})"


def _describe_clash(clash: SpellingClash) -> str:
    named = " and ".join(_describe_spelling(s) for s in clash.spellings)
    if clash.spellings[0].role in {"public", "newer"}:
        advice = "remove " + " and ".join(
            f"'{s.spelling}'" for s in clash.spellings[1:]
        )
    else:
        advice = "keep only one of them"
    return f"{named} name the same field ({advice})"


class SpellingClashError(LedgerError):
    """A document spells one field more than one way in one mapping.

    ``clashes`` holds one :class:`SpellingClash` per field and mapping, in
    document order, each carrying its ``location``; ``location`` is the first
    of them. A document must hold one spelling per field (Ting Sun, 6 Dec
    2026): a reader never picks between two values.
    """

    def __init__(self, location: str, clashes: tuple[SpellingClash, ...]) -> None:
        self.location = location or "<root>"
        self.clashes = tuple(
            clash if clash.location else replace(clash, location=self.location)
            for clash in clashes
        )
        # Clashes are described in their own order; consecutive ones at the
        # same location share one heading, so the text never reorders them.
        parts: list[tuple[str, list[str]]] = []
        for clash in self.clashes:
            if not parts or parts[-1][0] != clash.location:
                parts.append((clash.location, []))
            parts[-1][1].append(_describe_clash(clash))
        super().__init__(
            "; ".join(
                f"More than one spelling of a field at {where}: " + "; ".join(text)
                for where, text in parts
            )
            + "."
        )


def nodes(document: object) -> typing.Iterator[tuple[str, str, dict]]:
    """Yield ``(class name, location, mapping)`` for each model node in *document*.

    The document is walked as written, mappings in key order and lists in
    item order, and each mapping at a place :func:`containers` lists is
    yielded before the nodes inside it. A key of a model node is followed by
    the field it names over the whole lineage, so a block still written
    under an older spelling (``model.control.output_file``) is walked as the
    class its field holds today. The location names the list index or
    mapping key actually taken (``sites[1].properties.stebbs``).
    """
    yield from _nodes_in(document, (), "")


@cache
def _places() -> tuple[dict[tuple[str, ...], str], frozenset[tuple[str, ...]]]:
    """Return the class at each container path, and every prefix of a path."""
    classes = dict(containers())
    prefixes = {path[:end] for path in classes for end in range(len(path) + 1)}
    return classes, frozenset(prefixes)


def _nodes_in(
    node: object, path: tuple[str, ...], where: str
) -> typing.Iterator[tuple[str, str, dict]]:
    classes, prefixes = _places()
    if isinstance(node, dict):
        owner = classes.get(path)
        if owner is not None:
            yield owner, where, node
        for key, child in node.items():
            for step in (_field_step(owner, key), "{}"):
                if (*path, step) in prefixes:
                    yield from _nodes_in(child, (*path, step), _join(where, str(key)))
                    break
    elif isinstance(node, list) and (*path, "[]") in prefixes:
        for index, child in enumerate(node):
            yield from _nodes_in(child, (*path, "[]"), f"{where}[{index}]")


def _field_step(owner: str | None, key: object) -> str:
    """Return the key of today's layout that *key*, written in *owner*, names.

    A spelling the ledger renamed (``output_file``) names its field's name
    today (``output``); a spelling folded into a block, and any key the
    ledger does not know, is taken as written.
    """
    if owner is None or not isinstance(key, str):
        return str(key)
    name = _replay(owner, _LINEAGE[-1], True).names.get(key)
    return name if name and "." not in name else key


def _join(where: str, key: str) -> str:
    return f"{where}.{key}" if where else key


def _clash_in(node: dict, owner: str, keys: list[str], where: str) -> SpellingClash:
    spellings = spellings_by_age(owner, keys)
    name = name_at(owner, _as_recorded(owner, keys[0]), _LINEAGE[-1])
    return SpellingClash(owner, name or spellings[0].spelling, spellings, where)


@cache
def _fold_blocks(owner: str) -> frozenset[str]:
    """Return the keys of *owner* that hold a block a fold moved fields into."""
    names = _replay(owner, _LINEAGE[-1], True).names.values()
    return frozenset(name.split(".", 1)[0] for name in names if name and "." in name)


@cache
def _block_keys(owner: str, key: str) -> frozenset[str]:
    """Return the keys that mark a mapping under *key* of *owner* as a block.

    They are the keys of the class the field holds today (its field names,
    their aliases and every spelling the ledger records for that class,
    added fields such as ``stebbs.parameters`` included) and the leaves of
    the fields a fold moved under *key* with their flat spellings (not the
    spellings of the switch *key* itself once was), less the keys of a
    value wrapper (``value``, ``ref``), so a wrapped value is never read as
    a block.
    """
    found: set[str] = set()
    cls = _model_classes().get(owner)
    field = cls.model_fields.get(key) if cls is not None else None
    if field is not None:
        for held, _ in _held_models(field.annotation):
            if held.__module__ == _VALUE_WRAPPERS:
                continue
            for name, info in held.model_fields.items():
                found.update(spelling for spelling in (name, info.alias) if spelling)
            found.update(_replay(held.__name__, _LINEAGE[-1], True).names)
    prefix = f"{key}."
    replayed = _replay(owner, _LINEAGE[-1], True)
    switch = replayed.fields.get(key)
    for spelling, name in replayed.names.items():
        if name and name.startswith(prefix):
            found.add(name.removeprefix(prefix))
            if replayed.fields.get(spelling) != switch:
                found.add(spelling.removeprefix(prefix))
    wrapper = import_module(_VALUE_WRAPPERS).RefValue.model_fields
    return frozenset(found - set(wrapper))


def holds_block(owner: str, key: object, value: object) -> bool:
    """Return whether *key* of *owner* holds a block a fold moved fields into.

    The one test that tells a block of fields from a value: *key* is a key
    a fold moved fields under (``stebbs`` under ``model.physics``) and
    *value* is a mapping holding at least one key of the block's class
    (:func:`_block_keys`): a field of that class, including one added to it
    (``parameters``), or a field the fold moved there, written as its leaf or
    one of its flat spellings. Anything else under that key (``stebbs:
    {value: 1}``, ``stebbs: {value: 0, units: "1"}``) is the flat switch the
    fold replaced, written as a value. This is the rule the converter's
    STEBBS fold applies (a nested key, ``enabled`` or ``parameters``
    included, marks the block). The spelling check and the rename and drop
    steps use it.
    """
    if key not in _fold_blocks(owner) or not isinstance(value, dict):
        return False
    marks = _block_keys(owner, key)
    return any(leaf in marks for leaf in value if isinstance(leaf, str))


def _spellings_written(owner: str, key: object, value: object) -> list[str]:
    """Return the spellings *key* (holding *value*) writes in a mapping of *owner*.

    A key holding a fold's block writes each of its keys as the dotted
    spelling ``<key>.<leaf>``; any other key writes itself. A key that
    itself contains a dot (``"stebbs.capacitance"`` written as one key) is
    no spelling of any field: the dotted form is reserved for a key inside a
    block, so such a key is left for the model to report as unknown.
    """
    if holds_block(owner, key, value):
        return [f"{key}.{leaf}" for leaf in value if isinstance(leaf, str)]
    return [key] if isinstance(key, str) and "." not in key else []


def _field_named(owner: str, replayed: _Replay, spelling: str) -> int | None:
    """Return the field *spelling* names in a mapping of *owner*, or ``None``.

    The one place a spelling is mapped to a field: by the ledger's identity
    over the whole lineage, a dotted spelling inside a fold's block naming
    the field the fold moved there.
    """
    recorded = _as_recorded(owner, spelling)
    name = replayed.names.get(recorded)
    if recorded != spelling and not (
        name and name.startswith(spelling.split(".", 1)[0] + ".")
    ):
        return None
    return replayed.fields.get(recorded)


def _fields_in(owner: str, node: dict) -> dict[int, list[str]]:
    """Group the keys of *node*, a mapping of *owner*, by the field each names.

    A key names a field by the ledger's identity over the whole lineage. A
    key holding a block that a fold moved fields into (``stebbs`` under
    ``model.physics``) is that block, not a spelling: each key inside it is
    read as the dotted spelling ``stebbs.<key>`` and names the field the fold
    moved there, written as the field's leaf or as one of its flat spellings
    (the fold accepts both). So a folded field spelt twice is found across
    the flat and the nested form and inside the block. Spellings come in the
    order the mapping holds them.
    """
    replayed = _replay(owner, _LINEAGE[-1], True)
    groups: dict[int, list[str]] = {}
    for key, value in node.items():
        for spelling in _spellings_written(owner, key, value):
            field = _field_named(owner, replayed, spelling)
            if field is not None:
                groups.setdefault(field, []).append(spelling)
    return groups


def find_spelling_clashes(document: object) -> tuple[SpellingClash, ...]:
    """Return every field that one model node of *document* spells more than once.

    The one check that a document holds one spelling per field. Each model
    node (:func:`nodes`) is read as written, in document order; its keys are
    grouped by the ledger's field identity over the whole lineage
    (:func:`_fields_in`), so a field is found whatever its spellings' ages,
    including retired fields, public aliases, accepted spellings and a field
    a fold moved into a nested block. It needs no schema label: the ledger
    never gives one spelling of a class to two fields (its replay refuses
    such an event). The clashes come in the order the file holds them: by
    the place of the first of their keys, so a clash inside a nested block
    written before a sibling clash of the enclosing node comes first.
    """
    found = [
        (where, node, keys, _clash_in(node, owner, keys, where))
        for owner, where, node in nodes(document)
        for keys in _fields_in(owner, node).values()
        if len(keys) > 1
    ]
    if len(found) < 2:
        return tuple(clash for *_, clash in found)
    order = _key_order(document)  # walked only when there is an order to give
    return tuple(
        clash
        for *_, clash in sorted(
            found,
            key=lambda item: min(
                _key_place(order, item[0], item[1], key) for key in item[2]
            ),
        )
    )


def node_clashes(node: dict, owner: str, where: str = "") -> tuple[SpellingClash, ...]:
    """Return every field that *node*, one mapping of *owner*, spells twice.

    The check :func:`find_spelling_clashes` runs on each node, for handler
    code that moves a field out of a mapping or into a block (a fold, a
    block lifted to a new key) and must not choose between two values.
    """
    return tuple(
        _clash_in(node, owner, keys, where)
        for keys in _fields_in(owner, node).values()
        if len(keys) > 1
    )


def _key_order(document: object) -> dict[tuple[str, str], int]:
    """Return the place of every mapping key of *document*, in file order.

    Keys are named by the location of their mapping (as :func:`nodes` names
    it) rather than by the mapping object, since a YAML alias puts one
    mapping at several places.
    """
    order: dict[tuple[str, str], int] = {}

    def visit(node: object, where: str, above: frozenset[int]) -> None:
        if id(node) in above:  # a recursive YAML alias: its keys are already placed
            return
        if isinstance(node, dict):
            for key, child in node.items():
                order[where, str(key)] = len(order)
                visit(child, _join(where, str(key)), above | {id(node)})
        elif isinstance(node, list):
            for index, child in enumerate(node):
                visit(child, f"{where}[{index}]", above | {id(node)})

    visit(document, "", frozenset())
    return order


def _key_place(
    order: dict[tuple[str, str], int], where: str, node: dict, key: str
) -> int:
    """Return the file place of *key*, a spelling read in *node* at *where*."""
    if key in node:
        return order[where, key]
    block, leaf = key.split(".", 1)
    return order.get((_join(where, block), leaf), order[where, block])


def refuse_spelling_clashes(document: object) -> None:
    """Raise :class:`SpellingClashError` if *document* spells a field twice.

    A route that reads a document calls this (or raises its own subclass of
    :class:`SpellingClashError` from :func:`find_spelling_clashes`, as the
    converter does) on the document as written, before any rename.
    """
    clashes = find_spelling_clashes(document)
    if clashes:
        raise SpellingClashError(clashes[0].location, clashes)


def _guard(node: dict, owner: str, spelling: str, extra: str, where: str) -> None:
    """Refuse when *node* holds another spelling of *spelling*'s field.

    The spellings are grouped exactly as the document check groups them
    (:func:`_fields_in`), so a step refuses whatever :func:`node_clashes`
    reports for the field, and *extra* (the key a rename writes) besides.
    """
    field = _field_named(owner, _replay(owner, _LINEAGE[-1], True), spelling)
    held = _fields_in(owner, node).get(field, []) if field is not None else []
    if spelling not in held:
        held = [spelling, *held]
    if extra in node and extra not in held:
        held.append(extra)
    if len(held) > 1:
        raise SpellingClashError(where, (_clash_in(node, owner, held, where),))


def rename_key(node: dict, owner: str, old: str, new: str, where: str = "") -> bool:
    """Rename key *old* to *new* in *node*, a mapping of *owner*, in place.

    The one way a reader applies a ledger rename. The new key takes the old
    key's place in the mapping. A rename never overwrites or drops a value:
    when the mapping holds any other spelling of the field (by the ledger's
    field identity, not only *new*), :class:`SpellingClashError` names them
    all and nothing changes. A route checks the whole document first
    (:func:`refuse_spelling_clashes`), so this guard meets only spellings that
    handler code brought together after that, reported as they then stand.
    When *new* holds a block a fold moved fields into (``stebbs`` beside the
    old switch ``stebbs_method``), *old* is left in place for the fold, which
    moves the switch into that block, unless the block already spells the
    same field (``stebbs: {enabled: ...}``), which is refused like any other
    clash. Returns whether a rename happened
    (``False`` when *old* is absent or left for the fold).
    """
    if old not in node:
        return False
    if new in node and holds_block(owner, new, node[new]):
        _guard(node, owner, old, old, where)
        return False
    _guard(node, owner, old, new, where)
    items = list(node.items())
    node.clear()
    node.update((new if key == old else key, value) for key, value in items)
    return True


def drop_key(node: dict, owner: str, spelling: str, where: str = "") -> bool:
    """Remove the retired field *spelling* from *node*, a mapping of *owner*.

    The one way a reader drops a field the ledger retired. Like
    :func:`rename_key` it never chooses between two values: when another key
    of the mapping spells the same field, :class:`SpellingClashError` names
    them all and nothing is removed. Returns whether a key was removed.
    """
    if spelling not in node:
        return False
    _guard(node, owner, spelling, spelling, where)
    node.pop(spelling)
    return True


def _unshared(document: object) -> object:
    """Return a copy of *document* in which no mapping or list appears twice.

    A YAML alias puts one mapping at several places; renaming a key in place
    would rename it at every place, under whatever class each place holds.
    Each place gets its own copy, except where a recursive alias refers back
    to a mapping or list that encloses it: that reference keeps pointing at
    the enclosing copy, so the copy has the same cycle and the walk ends.
    """
    building: dict[int, object] = {}

    def copy(node: object) -> object:
        if not isinstance(node, (dict, list)):
            return node
        if id(node) in building:
            return building[id(node)]
        fresh: dict | list = {} if isinstance(node, dict) else []
        building[id(node)] = fresh
        if isinstance(node, dict):
            fresh.update((key, copy(child)) for key, child in node.items())
        else:
            fresh.extend(copy(child) for child in node)
        del building[id(node)]
        return fresh

    return copy(document)


def _renames_in(owner: str, node: dict) -> list[tuple[str, str]]:
    """Return ``(spelling, name today)`` for each old spelling in *node*.

    *node* is a mapping of *owner*. Spellings are read exactly as
    :func:`find_spelling_clashes` reads them (:func:`_spellings_written`,
    :func:`_field_named`): a key, or ``block.leaf`` for a key inside a block
    a fold moved fields into. A spelling is listed when it names a field
    that is still live under another name today; retired fields, live public
    aliases (the physics families read them) and guarded spellings
    (:func:`guarded_spellings`) are left as written.
    """
    replayed = _replay(owner, _LINEAGE[-1], True)
    leave = replayed.public | guarded_spellings(owner)
    found = []
    for key, value in node.items():
        for spelling in _spellings_written(owner, key, value):
            if _field_named(owner, replayed, spelling) is None:
                continue
            recorded = _as_recorded(owner, spelling)
            today = replayed.names.get(recorded)
            if today is None or today == spelling or recorded in leave:
                continue
            found.append((spelling, today))
    return found


def _replace_key(mapping: dict, old: str, new: str, value: object) -> None:
    """Put *value* under *new* in *mapping*, in the place *old* held."""
    items = list(mapping.items())
    mapping.clear()
    mapping.update((new, value) if key == old else (key, held) for key, held in items)


def _rename_spelling(
    node: dict, owner: str, spelling: str, today: str, where: str
) -> bool:
    """Move *spelling* in *node* to *today*, its field's name; return whether it moved.

    Three moves, all keeping the field's single value: a flat key renamed
    in place (:func:`rename_key`); a leaf inside a fold's block renamed in
    place (``stebbs.rcmethod`` -> ``stebbs.capacitance``); a flat key moved
    into its fold's block (``rc_method`` -> ``stebbs.capacitance``), the
    block created at the key's place when absent. A flat key whose block
    key holds something other than a block (the flat switch the fold
    replaced) is left for handler code. Before any move, a second spelling
    of the field in *node* raises :class:`SpellingClashError`.
    """
    if "." in spelling:
        block, leaf = spelling.split(".", 1)
        target_block, target_leaf = today.split(".", 1) if "." in today else ("", "")
        if target_block != block:
            return False
        _guard(node, owner, spelling, spelling, where)
        _replace_key(node[block], leaf, target_leaf, node[block][leaf])
        return True
    if "." not in today:
        return rename_key(node, owner, spelling, today, where)
    block, leaf = today.split(".", 1)
    if block in node and not holds_block(owner, block, node[block]):
        return False
    _guard(node, owner, spelling, spelling, where)
    value = node[spelling]
    if block in node:
        node[block][leaf] = value
        del node[spelling]
    else:
        _replace_key(node, spelling, block, {leaf: value})
    return True


def rename_to_today(
    document: object,
) -> tuple[object, tuple[tuple[str, str, str], ...]]:
    """Rename every old spelling in *document* to its field's name today.

    The one rename step a reader applies with no schema label: each model
    node (:func:`nodes`) is read with the field identity
    :func:`find_spelling_clashes` uses, and each old spelling
    (:func:`_renames_in`) is moved by :func:`_rename_spelling`, which never
    overwrites or drops a value. Guarded spellings, retired fields and live
    public aliases are left as written. When anything is renamed the
    document is first copied so that no mapping is shared
    (:func:`_unshared`); the input is then left untouched.

    Returns
    -------
    tuple
        The document (the same object when nothing was renamed) and
        ``(location, old, new)`` for each move, ``old`` and ``new`` written as
        in the node (``stebbs.rcmethod``).
    """
    if not any(_renames_in(owner, node) for owner, _, node in nodes(document)):
        return document, ()
    document = _unshared(document)
    moved = []
    for owner, where, node in list(nodes(document)):
        for spelling, today in _renames_in(owner, node):
            if _rename_spelling(node, owner, spelling, today, where):
                moved.append((where, spelling, today))
    return document, tuple(moved)
