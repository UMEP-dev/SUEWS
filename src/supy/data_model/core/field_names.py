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
is the ledger's first reader, and it only checks; it renames nothing (Ting
Sun, 8 Dec 2026). Before any version step it runs two checks on the document
as read: :func:`find_spelling_clashes`, and :func:`find_old_spellings` with
the file's label, which refuses a spelling the ledger records as replaced at
or before that label (:class:`OldSpellingError`, stating only what the
ledger records: the spelling, the label, today's name or the guarded step
that moves its value, and the last schema that used it as the name, so the
user can convert from that version). Every rename is then done by the
converter's own version steps, unchanged. A spelling newer than the label
is left as written, as before. Whether a key holds a block is read from
today's model (:func:`holds_block`). The loader, the key pre-check
(``validation/pipeline/phase_a.py``), ``physics_families.py`` and the bridge
column maps still read their own tables until later steps of #2690. This
module imports nothing from them.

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
    STEBBS controls added at 2026.6.dev4, which the loader takes). It ranks
    as a legacy spelling; the older-than-label check lets it pass, since a
    reader still takes it.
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
  ``frontal_area_index`` synonyms in the ``2026.5`` cycle, profile key forms);
  those stay in the handlers.
- Nested physics-family input forms (``storage_heat.ohm.include_qf``); they
  are value forms read by ``physics_families``.
- Fields still accepted but ignored ahead of removal (``gdd_full``,
  ``sdd_full``, ``lai_type`` at ``2026.6.dev23``); they get a ``retire`` when
  a schema drops them.
"""

from dataclasses import dataclass
from functools import cache, lru_cache
from importlib import import_module, resources
from importlib.resources.abc import Traversable
import typing

from pydantic import BaseModel
from pydantic.fields import FieldInfo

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

    The renames the ledger records for *owner*
    (and the classes it inherits from), followed to today's name, without
    the live public aliases, which the physics families fold first, and
    without retired spellings. It includes the spellings of fields that
    value-dependent handler code moves (``output_file``, the soil ``depth``;
    the ``guard`` column names them), which no reader may rename by key. A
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
    shape = SHAPE_NESTED if "." in spelling else SHAPE_FLAT
    _, role = rank(owner, spelling, _LINEAGE[-1])
    return shape, role, _leaving(owner, spelling)[0]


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
        _, role = rank(owner, spelling, _LINEAGE[-1])
        event = _leaving(owner, spelling)[1]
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
    document order, each carrying its ``location`` (``""`` for the root);
    ``location`` is the first of them (``<root>`` for the root). A document must hold one spelling per field (Ting Sun, 6 Dec
    2026): a reader never picks between two values.
    """

    def __init__(self, location: str, clashes: tuple[SpellingClash, ...]) -> None:
        self.location = location or "<root>"
        # A clash keeps its own location; "" is the document's root.
        self.clashes = tuple(clashes)
        # Clashes are described in their own order; consecutive ones at the
        # same location share one heading, so the text never reorders them.
        parts: list[tuple[str, list[str]]] = []
        for clash in self.clashes:
            if not parts or parts[-1][0] != (clash.location or "<root>"):
                parts.append((clash.location or "<root>", []))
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
    for owner, where, node, _, _ in _walk(document):
        yield owner, where, node


@cache
def _places() -> tuple[dict[tuple[str, ...], str], frozenset[tuple[str, ...]]]:
    """Return the class at each container path, and every prefix of a path."""
    classes = dict(containers())
    prefixes = {path[:end] for path in classes for end in range(len(path) + 1)}
    return classes, frozenset(prefixes)


Steps = tuple[object, ...]


def _walk(
    document: object,
) -> typing.Iterator[tuple[str, str, dict, Steps, tuple[int, ...]]]:
    """Yield each model node with the keys that reach it and its file place.

    ``steps`` are the mapping keys and list indexes taken from the root;
    ``place`` gives the position of each of them in its container, so
    comparing places compares positions in the file. The walk follows only
    the container paths of today's layout, so its depth is bounded even for
    a document with a recursive YAML alias.
    """
    yield from _walk_in(document, (), "", (), ())


def _walk_in(
    node: object,
    path: tuple[str, ...],
    where: str,
    steps: Steps,
    place: tuple[int, ...],
) -> typing.Iterator[tuple[str, str, dict, Steps, tuple[int, ...]]]:
    classes, prefixes = _places()
    if isinstance(node, dict):
        owner = classes.get(path)
        if owner is not None:
            yield owner, where, node, steps, place
        for position, (key, child) in enumerate(list(node.items())):
            for step in (_field_step(owner, key), "{}"):
                if (*path, step) in prefixes:
                    yield from _walk_in(
                        child,
                        (*path, step),
                        _join(where, str(key)),
                        (*steps, key),
                        (*place, position),
                    )
                    break
    elif isinstance(node, list) and (*path, "[]") in prefixes:
        for index, child in enumerate(list(node)):
            yield from _walk_in(
                child,
                (*path, "[]"),
                f"{where}[{index}]",
                (*steps, index),
                (*place, index),
            )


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
    name = name_at(owner, keys[0], _LINEAGE[-1])
    return SpellingClash(owner, name or spellings[0].spelling, spellings, where)


@cache
def _fold_blocks(owner: str) -> frozenset[str]:
    """Return the keys of *owner* that hold a block a fold moved fields into."""
    names = _replay(owner, _LINEAGE[-1], True).names.values()
    return frozenset(name.split(".", 1)[0] for name in names if name and "." in name)


@cache
def _today_field(owner: str, name: str) -> FieldInfo | None:
    """Return today's field of class *owner* written as *name* (or its alias)."""
    cls = _model_classes().get(owner)
    for field_name, info in (cls.model_fields if cls is not None else {}).items():
        if name in {field_name, info.alias}:
            return info
    return None


@cache
def _held_class(owner: str, name: str) -> tuple[type, tuple[str, ...]] | None:
    """Return the model class today's field *name* of *owner* holds, with its hops.

    Value wrappers (``RefValue``) are not classes a document writes as a
    block, so a field holding only those holds no class. ``None`` when the
    field is unknown or holds no model class.
    """
    info = _today_field(owner, name)
    if info is None:
        return None
    held = [
        (cls, hops)
        for cls, hops in _held_models(info.annotation)
        if cls.__module__ != _VALUE_WRAPPERS
    ]
    return held[0] if held else None


def holds_block(owner: str, key: object, value: object) -> bool:
    """Return whether *key* of *owner* holds a block a fold moved fields into.

    Decided by today's model, never by the mapping's contents: *key* is a
    key a fold moved fields under (``stebbs`` under ``model.physics``,
    ``forcing`` under ``model.control``), today's field *key* is annotated
    with a model class, and *value* is a mapping. So ``forcing: {}`` is the
    (empty) block. One key reuses an old spelling with another shape:
    ``stebbs`` was the 0/1/2 switch the fold replaced, so an older file's
    ``stebbs: {value: 1}`` reads as a block here; telling the two apart
    needs the file's label, and the converter's STEBBS step (which has it)
    owns that case and its duplicate check.
    """
    if key not in _fold_blocks(owner) or not isinstance(value, dict):
        return False
    held = _held_class(owner, key)
    return held is not None and held[1] == ()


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
    over the whole lineage. Only a spelling the ledger records names a field;
    a dotted spelling inside a fold's block names the field the fold moved
    there only when the ledger records that dotted spelling (the fold's
    target, ``stebbs.capacitance``, ``forcing.file``). Nothing is inferred
    from a prefix, so an unknown key inside a block (``forcing.forcing_file``,
    or an old leaf such as ``stebbs.rcmethod``) is no spelling of any field.
    """
    return replayed.fields.get(spelling)


def _fields_in(owner: str, node: dict) -> dict[int, list[str]]:
    """Group the keys of *node*, a mapping of *owner*, by the field each names.

    A key names a field by the ledger's identity over the whole lineage. A
    key holding a block that a fold moved fields into (``stebbs`` under
    ``model.physics``) is that block, not a spelling: each key inside it is
    read as the dotted spelling ``stebbs.<key>``, which names a field only
    when the ledger records it (the leaf a fold moved the field to). So a
    folded field spelt flat beside its leaf in the block is found; an old
    spelling inside the block (``stebbs.rcmethod``) names nothing here and
    is left to the loader's STEBBS fold, which reads and checks it.
    Spellings come in the order the mapping holds them.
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
        (_spelling_place(node, place, keys), _clash_in(node, owner, keys, where))
        for owner, where, node, _, place in _walk(document)
        for keys in _fields_in(owner, node).values()
        if len(keys) > 1
    ]
    return tuple(clash for _, clash in sorted(found, key=lambda item: item[0]))


def _spelling_place(
    node: dict, place: tuple[int, ...], keys: list[str]
) -> tuple[int, ...]:
    """Return the file place of the first of *keys*, spellings read in *node*.

    A key of *node* sits at its position after the node's own place; a
    dotted spelling ``block.leaf`` sits at the leaf's position inside the
    block, after the block's.
    """
    order = list(node)
    placed = []
    for key in keys:
        if key in node:
            placed.append((*place, order.index(key)))
            continue
        block, leaf = key.split(".", 1)
        placed.append((*place, order.index(block), list(node[block]).index(leaf)))
    return min(placed)


def refuse_spelling_clashes(document: object) -> None:
    """Raise :class:`SpellingClashError` if *document* spells a field twice.

    A route that reads a document calls this (or raises its own subclass of
    :class:`SpellingClashError` from :func:`find_spelling_clashes`, as the
    converter does) on the document as written, before any rename.
    """
    clashes = find_spelling_clashes(document)
    if clashes:
        raise SpellingClashError(clashes[0].location, clashes)


@dataclass(frozen=True)
class OldSpelling:
    """A spelling the ledger records as replaced at or before the document's label.

    ``location`` is the mapping it sits in (``""`` for the root),
    ``replaced_at`` the version of the event that replaced it, and
    ``name_today`` the field's name today (dotted for a field a fold moved
    into a block; ``None`` when the field was retired since). ``was_name_at``
    is the last schema of the lineage at which the spelling was the field's
    own name, or ``None`` when no schema the converter reads used it as the
    name (it was replaced at the lineage root, or inside a collapsed dev
    cycle). ``guard`` names the value-dependent migration on the way from
    the spelling to today, if any: such a spelling cannot be renamed by
    hand, because its value changes meaning.
    """

    owner: str
    location: str
    spelling: str
    replaced_at: str
    was_name_at: str | None
    name_today: str | None
    guard: str | None


def _replaced(owner: str, spelling: str, version: str) -> Event | None:
    """Return the event that replaced *spelling* of *owner* by *version*, if any.

    A spelling is replaced when, replayed to *version*, it names a field
    under another spelling and is neither a public alias nor an accepted
    spelling there. The event returned is the first ``rename`` or ``fold``
    that took *spelling* as its old key.
    """
    replayed = _replay(owner, version, True)
    name = replayed.names.get(spelling)
    if name is None or name == spelling or spelling in replayed.public:
        return None
    scope = _scope(owner)
    stop = _index(version)
    events = [
        event
        for event in _ordered()
        if event.owner in scope
        and event.old == spelling
        and _index(event.at) <= stop
    ]
    if any(event.kind == "accept" for event in events):
        return None
    moved = [event for event in events if event.kind in {"rename", "fold"}]
    return moved[0] if moved else None


def _was_name_at(owner: str, spelling: str, replaced: Event) -> str | None:
    """Return the last lineage schema, before *replaced*, at which *spelling* was the name."""
    for index in range(_index(replaced.at) - 1, -1, -1):
        version = _LINEAGE[index]
        if _replay(owner, version, True).names.get(spelling) == spelling:
            return version
    return None


def _guard_on_the_way(owner: str, replaced: Event) -> str | None:
    """Return the guard of the first guarded event from *replaced* on to today."""
    scope = _scope(owner)
    events = _ordered()
    current = replaced.old
    for event in events[events.index(replaced) :]:
        if event.owner not in scope or event.old != current:
            continue
        if event.kind in {"rename", "fold", "retire"}:
            if event.guard:
                return event.guard
            if event.new is None:
                return None
            current = event.new
    return None


def find_old_spellings(document: object, label: str) -> tuple[OldSpelling, ...]:
    """Return every spelling in *document* replaced at or before the file's *label*.

    The check that a document labelled *label* writes no spelling the
    ledger shows was replaced at or before that label (Ting Sun, 8 Dec
    2026): such a file cannot have been written under that label, so no
    version step for it is meant to rename the spelling, and a reader must
    not guess the era of its value. Model nodes are read as
    :func:`find_spelling_clashes` reads them, and only spellings the ledger
    records are judged; a key it does not know, a spelling newer than
    *label* and a retired field are left to the version steps and the
    loader. Spellings come in the order the file holds them. An unknown
    *label* raises :class:`LedgerError`.
    """
    _index(label)
    found = []
    for owner, where, node, _, place in _walk(document):
        today = _replay(owner, _LINEAGE[-1], True)
        for key, value in node.items():
            for spelling in _spellings_written(owner, key, value):
                if today.fields.get(spelling) is None:
                    continue
                event = _replaced(owner, spelling, label)
                if event is None:
                    continue
                found.append((
                    _spelling_place(node, place, [spelling]),
                    OldSpelling(
                        owner,
                        where,
                        spelling,
                        event.at,
                        _was_name_at(owner, spelling, event),
                        today.names.get(spelling),
                        _guard_on_the_way(owner, event),
                    ),
                ))
    return tuple(old for _, old in sorted(found, key=lambda item: item[0]))


def _describe_old(old: OldSpelling) -> str:
    where = f"{old.location}.{old.spelling}" if old.location else old.spelling
    if old.guard:
        today = (
            f"a conversion step moves it to today's '{old.name_today}' and "
            f"changes its value on the way ({old.guard}), so it cannot be "
            "renamed by hand"
        )
    elif old.name_today:
        today = f"today's name is '{old.name_today}'"
    else:
        today = "the field has been retired since"
    era = (
        f"it was the field's name at schema {old.was_name_at}"
        if old.was_name_at
        else "no schema the converter reads used it as the field's name"
    )
    return f"'{where}' was replaced at schema {old.replaced_at} ({today}; {era})"


class OldSpellingError(LedgerError):
    """A document writes spellings replaced at or before its own schema label.

    ``label`` is the label the document was read under and ``spellings``
    holds one :class:`OldSpelling` per spelling, in document order. The
    message states, for each spelling, only what the ledger records: where
    it sits, the version that replaced it, today's name or the guarded
    step that moves it, and the last schema that used it as the name.
    """

    def __init__(self, label: str, spellings: tuple[OldSpelling, ...]) -> None:
        self.label = label
        self.spellings = tuple(spellings)
        eras = [old.was_name_at for old in self.spellings if old.was_name_at]
        advice = []
        if eras:
            advice.append(
                "If the file was written for an older schema, convert it from "
                f"that version (suews convert -f {min(eras, key=_index)} for the "
                "oldest schema named above)."
            )
        if any(not old.was_name_at and not old.guard for old in self.spellings):
            advice.append(
                "A spelling no schema the converter reads used as the name has "
                "no version to convert from: write today's name for it."
            )
        if any(not old.was_name_at and old.guard for old in self.spellings):
            advice.append(
                "A guarded spelling with no version to convert from needs its "
                "value set under today's field by its meaning (see the "
                "transition guide)."
            )
        super().__init__(
            f"The file is labelled schema {label} but writes "
            f"{len(self.spellings)} field name(s) replaced at or before that "
            "label: "
            + "; ".join(_describe_old(old) for old in self.spellings)
            + ". "
            + " ".join(advice)
        )


def refuse_old_spellings(document: object, label: str) -> None:
    """Raise :class:`OldSpellingError` if *document* writes spellings older than *label*."""
    found = find_old_spellings(document, label)
    if found:
        raise OldSpellingError(label, found)
