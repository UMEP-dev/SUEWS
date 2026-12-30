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

The inventory is a plain text file with one event per row and its columns
separated by tabs. It was first written in #2693 and reached ``master``
through #2718; neither recorded a reason for the format, and the reason kept
here was recorded at Ting Sun's request (16 Dec 2026). The free-text cells (``reason``, ``source`` and ``note``)
contain commas, and ``source`` and ``note`` also double quotes, which a
comma-separated file would have to quote and escape; with tabs, :func:`_load`
simply splits each line. One event per row also makes a new event one added
line in a diff, and the file can be read without importing ``supy``
(``scripts/lint/check_rust_yaml_aliases.py`` has done so since #2784).

The format sets constraints on every row. No cell may contain a tab or a
line break, and :func:`_load` rejects a row with the wrong number of cells.
No cell may begin with a double quote, no row may begin with ``#``, and no
line may be blank: the lint script reads the file with Python's ``csv``
module, which takes a cell that begins with a double quote as quoted, and it
skips blank lines and lines beginning with ``#``, so such rows would read
differently there and in :func:`_load`.

A document must spell each field one way (Ting Sun, 6 Dec 2026).
:func:`find_spelling_clashes` is the one check: it groups each model node's
keys by the field they name over the whole lineage, and a route refuses a
document it finds anything in (:class:`SpellingClashError`).

The YAML converter (``upgrade_yaml`` in ``util/converter/yaml_upgrade.py``),
the strict loader and its bridge column maps, validation spelling readers,
the documentation extractors and the MCP knowledge lookup all
read this ledger directly (Ting Sun, 6--8 Dec 2026). Before any version step
the converter runs :func:`find_spelling_clashes` on the document as read;
every rename and retirement is then driven by the ledger views. The clash
check reads keys by name and joins two spellings only through events without
a guard (a guarded event, such as a sensor depth in mm becoming a layer
thickness in m, joins different quantities); the one key whose shape changed
(``model.physics.stebbs``, the old switch, now the STEBBS block) and
everything under it are left to the converter's STEBBS step and the model,
while a site's ``sites[].properties.stebbs`` block is checked like any
other. This module imports nothing from its readers.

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
    as a legacy spelling.
``reader``
    A compatibility spelling used only by raw selector readers. It never
    changes the schema, loader, converter or bridge-column views.
``fold``
    A flat key moves under a nested block; ``new`` is the dotted path inside
    the owner (``capacitance`` -> ``stebbs.capacitance``).
``retire``
    The field is dropped; ``reason`` says why and ``new`` is ``None``.

The kind and the version decide who acts on an event; no event carries a
per-reader switch; ``reader`` events record reader-only compatibility.
The readers that do not read this ledger yet do not all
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
A class split from another one (``WallInitialState`` from
``SurfaceInitialState`` at 2026.6.dev38) arrives with that class's fields: they
get no ``add``, and one that the new class leaves out is a ``retire`` whose
source is ``class split: <the other class>``.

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
pre-check of that time (``validation/pipeline/phase_a.py``) and
``yaml_upgrade``, in the keys the converter moves as code, in
the data-model classes and in the sample configurations) is either recorded
here or named by ``test/unit/test_field_names.py`` as out of scope. The ledger
includes legacy AnOHM spellings such as ``cpanohm``. The bridge derives
``ANOHM_COLUMNS`` from those entries in ``df_column_renames.py``.

Not recorded:

- Fortran-internal TYPE member renames (``FORTRAN_INTERNAL_RENAMES``); they
  never reach the YAML surface.
- Changes to accepted *values* (selector strings such as the retired
  ``frontal_area_index`` synonyms in the ``2026.5`` cycle, profile key forms);
  those stay in the handlers.
- Nested physics-family input forms (``storage_heat.ohm.include_qf``); they
  are value forms read by ``physics_families``.
- Fields still accepted but ignored ahead of removal (``gdd_full`` and
  ``sdd_full`` since ``2026.6.dev23``); they get a ``retire`` when a schema
  drops them.
"""

from collections.abc import Mapping
from dataclasses import dataclass, field as dataclass_field
from functools import cache, lru_cache
from importlib import import_module, resources
from importlib.resources.abc import Traversable
import typing

from pydantic import BaseModel

from ..configuration.version import CURRENT_SCHEMA_VERSION, SCHEMA_VERSIONS

KINDS: tuple[str, ...] = ("add", "rename", "alias", "accept", "reader", "fold", "retire")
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
        One of ``add``, ``rename``, ``alias``, ``accept``, ``reader``, ``fold``, ``retire``.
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
    """Return schema events in lineage order, excluding reader-only spellings."""
    return tuple(sorted(
        (event for event in EVENTS if event.kind != "reader"),
        key=lambda event: _index(event.at),
    ))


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
    events: tuple[Event, ...],
    owner: str,
    version: str,
    *,
    folds: bool,
    own_only: bool = False,
) -> _Replay:
    """Replay *events* of *owner* up to *version*, checking they agree.

    Raises
    ------
    LedgerError
        If an event changes a spelling that no longer names a field, or gives
        a field a spelling that already names another field.
    """
    stop = _index(version)
    scope = frozenset({owner}) if own_only else _scope(owner)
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
def _replay(
    owner: str, version: str, folds: bool, own_only: bool = False
) -> _Replay:
    return _replay_events(
        _ordered(), owner, version, folds=folds, own_only=own_only
    )


# Owners whose 2026.4 bridge column spellings map 1-to-1 to current YAML names
# (consumed by ``site.py`` and ``field_renames.rs``).
BRIDGE_OWNERS: tuple[str, ...] = (
    "ModelPhysics",
    "SurfaceProperties",
    "LAIParams",
    "VegetatedSurfaceProperties",
    "EvetrProperties",
    "DectrProperties",
    "ArchetypeProperties",
    "StebbsProperties",
    "SnowParams",
    "CO2Params",
)

# Guarded renames on non-bridge owners change the value's unit or shape
# (``ModelControl.output_file`` string -> ``output`` block,
# ``SoilObservationConfig.depth`` mm -> ``layer_depth`` m), so key-only
# readers must not apply them. Bridge-owner guarded renames
# (``stebbs_master_toggle``, ``setpoint_profile_split``,
# ``day_night_profile_scale``, ``ModelPhysics.soil_moisture_deficit``) stay in
# the key-only rename maps so raw-dict readers resolve legacy keys consistently.
_BRIDGE_OWNER_SET: frozenset[str] = frozenset(BRIDGE_OWNERS)


def _is_key_only_rename(event: Event) -> bool:
    return event.guard is None or event.owner in _BRIDGE_OWNER_SET


def owners() -> tuple[str, ...]:
    """Return every owner the ledger records, sorted."""
    return tuple(sorted({event.owner for event in EVENTS}))


@cache
def public_aliases(
    owner: str,
    version: str = CURRENT_SCHEMA_VERSION,
    *,
    own_only: bool = False,
) -> dict[str, str]:
    """Map every live public alias spelling of *owner* at *version* to its internal name."""
    replayed = _replay(owner, version, False, own_only=own_only)
    return {
        spelling: name
        for spelling, name in replayed.names.items()
        if spelling in replayed.public and name is not None and spelling != name
    }


@cache
def bridge_renames(
    owner: str | None = None,
    *,
    own_only: bool = False,
    root_version: str = "2026.4",
    version: str = CURRENT_SCHEMA_VERSION,
) -> dict[str, str]:
    """Map each legacy bridge column spelling to its flat name at *version*.

    Includes live names at *root_version*, later additions and explicit
    ``accept`` bridge spellings (e.g. ``#1830`` STEBBS PascalCase columns),
    excluding fields retired by *version*. With ``owner=None`` merges
    :data:`BRIDGE_OWNERS` and raises :class:`LedgerError` on any collision.
    """
    if owner is None:
        merged: dict[str, str] = {}
        for name in BRIDGE_OWNERS:
            for old, new in bridge_renames(
                name, own_only=True, root_version=root_version, version=version
            ).items():
                if merged.setdefault(old, new) != new:
                    raise LedgerError(
                        f"{old!r} maps to {merged[old]!r} and {new!r}"
                    )
        return merged

    scope = frozenset({owner}) if own_only else _scope(owner)
    root_replay = _replay(owner, root_version, False, own_only=own_only)
    curr_replay = _replay(owner, version, False, own_only=own_only)
    root_idx = _index(root_version)
    stop_idx = _index(version)

    # Collect candidate bridge roots in deterministic ledger order:
    # 1. live spellings at root_version that changed by version;
    # 2. first spellings of later additions and explicitly accepted columns.
    candidates: list[str] = []
    seen: set[str] = set()
    for spelling, at_root in root_replay.names.items():
        if at_root == spelling and spelling not in seen:
            seen.add(spelling)
            candidates.append(spelling)
    for event in _ordered():
        if event.owner not in scope or event.kind not in {"add", "accept"}:
            continue
        spelling = event.new if event.kind == "add" else event.old
        if spelling and spelling not in seen and root_idx < _index(event.at) <= stop_idx:
            seen.add(spelling)
            candidates.append(spelling)

    result: dict[str, str] = {}
    for root in candidates:
        target = curr_replay.names.get(root)
        if target is not None and target != root:
            result[root] = target
    return result


@cache
def unguarded_renames(
    owner: str | None = None,
    *,
    include_public: bool = False,
    own_only: bool = False,
    version: str = CURRENT_SCHEMA_VERSION,
) -> dict[str, str]:
    """Map every older spelling joined by key-safe events to its flat name at *version*.

    Excludes quantity-changing guarded events (such as ``depth`` in mm ->
    ``layer_depth`` in m, ``output_file`` -> ``output``, ``path`` -> ``dir``)
    so key-only readers never conflate distinct quantities, while retaining
    ``stebbs_master_toggle`` flat key renames (``stebbsmethod`` -> ``stebbs``).
    With ``owner=None`` merges every owner in the ledger without importing model
    classes, so data-model modules can call it safely at import time.
    """
    if owner is None:
        merged: dict[str, str] = {}
        for name in owners():
            for old, new in unguarded_renames(
                name,
                include_public=include_public,
                own_only=True,
                version=version,
            ).items():
                if merged.setdefault(old, new) != new:
                    raise LedgerError(
                        f"{old!r} maps to {merged[old]!r} and {new!r}"
                    )
        return merged

    scope = frozenset({owner}) if own_only else _scope(owner)
    stop_idx = _index(version)
    safe_events = tuple(
        event
        for event in _ordered()
        if event.owner in scope
        and _index(event.at) <= stop_idx
        and (event.kind != "rename" or _is_key_only_rename(event))
    )
    replayed = _replay_events(
        safe_events, owner, version, folds=False, own_only=own_only
    )
    return {
        spelling: name
        for spelling, name in replayed.names.items()
        if name is not None
        and spelling != name
        and (include_public or spelling not in replayed.public)
    }


@cache
def latest_legacy_names(
    owner: str,
    *,
    after_version: str = "2025.10",
    version: str = CURRENT_SCHEMA_VERSION,
) -> dict[str, str]:
    """Return ``{current_name: immediately_preceding_name}`` for *owner*'s own fields.

    Used by documentation extractors so each documented field records its most
    recent prior YAML spelling. Reads only *owner*'s own post-*after_version*
    key-safe ``rename`` / ``accept`` events whose target is still live at *version*.
    """
    start_idx = _index(after_version)
    stop_idx = _index(version)
    curr_replay = _replay(owner, version, False, own_only=True)
    result: dict[str, str] = {}
    for event in reversed(_ordered()):
        if (
            event.owner != owner
            or event.kind not in {"rename", "accept"}
            or not (start_idx < _index(event.at) <= stop_idx)
            or not _is_key_only_rename(event)
        ):
            continue
        if event.new and event.old and curr_replay.names.get(event.new) == event.new:
            result.setdefault(event.new, event.old)
    return result


@cache
def folded_leaves(
    owner: str,
    block: str,
    version: str = CURRENT_SCHEMA_VERSION,
    *,
    own_only: bool = False,
) -> dict[str, str]:
    """Map every flat spelling folded into *block* of *owner* to its nested leaf name.

    Excludes guarded master-toggle folds (such as ``stebbs`` -> ``stebbs.enabled``)
    whose value is decomposed by handler code rather than moved directly as a leaf.
    """
    scope = frozenset({owner}) if own_only else _scope(owner)
    stop_idx = _index(version)
    prefix = f"{block}."
    guarded_targets = {
        event.new
        for event in _ordered()
        if event.owner in scope
        and _index(event.at) <= stop_idx
        and event.kind == "fold"
        and event.guard is not None
        and event.new is not None
        and event.new.startswith(prefix)
    }
    names = _replay(owner, version, True, own_only=own_only).names
    return {
        spelling: target.removeprefix(prefix)
        for spelling, target in names.items()
        if target is not None
        and spelling != target
        and target.startswith(prefix)
        and target not in guarded_targets
    }


@cache
def known_spellings(
    owner: str,
    current_name: str,
    *,
    own_only: bool = False,
    version: str = CURRENT_SCHEMA_VERSION,
) -> tuple[str, ...]:
    """Return ``(current_name, ...)`` with every public alias and prior spelling of *current_name*.

    Includes reader-only compatibility spellings, live public aliases and key-safe
    historical renames for *current_name*
    on *owner*. When *current_name* was retired by *version*, returns every
    spelling that belonged to the same field identity before retirement.
    """
    scope = frozenset({owner}) if own_only else _scope(owner)
    stop_idx = _index(version)
    safe_events = tuple(
        event
        for event in _ordered()
        if event.owner in scope
        and _index(event.at) <= stop_idx
        and (event.kind != "rename" or _is_key_only_rename(event))
    )
    replayed = _replay_events(
        safe_events, owner, version, folds=False, own_only=own_only
    )
    result: list[str] = [current_name]
    seen: set[str] = {current_name}
    target_field = replayed.fields.get(current_name)
    for spelling, mapped in replayed.names.items():
        if spelling in seen:
            continue
        if mapped == current_name or (
            target_field is not None and replayed.fields.get(spelling) == target_field
        ):
            seen.add(spelling)
            result.append(spelling)
    for event in EVENTS:
        if (
            event.kind == "reader"
            and event.owner in scope
            and _index(event.at) <= stop_idx
            and event.new == current_name
            and event.old not in seen
        ):
            seen.add(event.old)
            result.append(event.old)
    return tuple(result)


@cache
def bridge_columns(
    owner: str,
    *,
    root_version: str = "2026.4",
    version: str = CURRENT_SCHEMA_VERSION,
) -> dict[str, str]:
    """Map each current field name of *owner* to its legacy ``df_state`` column spelling."""
    return {
        current: legacy
        for legacy, current in bridge_renames(
            owner, own_only=True, root_version=root_version, version=version
        ).items()
    }


@cache
def raw_reader_renames(owner: str | None = None) -> dict[str, str]:
    """Try bridge-era and later spellings before aliases retired by 2026.4.

    Keep ledger order within each group. The reverse map still selects the
    preferred bridge spelling before the reader walks these fallbacks.
    """
    names = unguarded_renames(owner, own_only=True, include_public=owner is not None)
    older = unguarded_renames(owner, own_only=True, version="2026.4")
    return {key: names[key] for key in sorted(names, key=older.__contains__)}


@cache
def raw_reader_reverse_names() -> dict[str, str]:
    """Preserve the generic raw reader's historical reverse-alias preference.

    Bridge roots took precedence in the former composed raw-YAML mapping.
    Fields introduced after the bridge epoch use their first ledger spelling.
    Keep the forward mapping separate: its event order supplies the fallback
    when the preferred spelling is absent.
    """
    reverse: dict[str, str] = {}
    for old, current in raw_reader_renames().items():
        reverse.setdefault(current, old)
    reverse.update({current: old for old, current in bridge_renames(None).items()})
    return reverse


@cache
def folded_bridge_columns(
    owner: str,
    block: str,
    *,
    root_version: str = "2026.4",
    version: str = CURRENT_SCHEMA_VERSION,
) -> dict[str, str]:
    """Map each leaf under *block* of *owner* to its *root_version* flat bridge column."""
    root_live = {
        spelling
        for spelling, target in _replay(
            owner, root_version, False, own_only=True
        ).names.items()
        if target == spelling
    }
    return {
        leaf: flat
        for flat, leaf in folded_leaves(
            owner, block, version=version, own_only=True
        ).items()
        if flat in root_live
    }


@cache
def legacy_soil_selectors() -> tuple[str, ...]:
    """Context checks prefer the last selector, then the bridge, then intermediates."""
    owner = "ModelPhysics"
    key = "soil_moisture"
    priority = (latest_legacy_names(owner)[key], bridge_columns(owner)[key])
    aliases = (old for old, current in raw_reader_renames(owner).items() if current == key)
    return tuple(dict.fromkeys((*priority, *aliases)))


@cache
def legacy_soil_observation_keys() -> tuple[str, ...]:
    """Return retired YAML ``SoilObservationConfig`` keys plus legacy ``df_state`` columns."""
    yaml_keys = {
        event.old
        for event in EVENTS
        if event.old
        and event.owner == "SoilObservationConfig"
        and event.kind in {"rename", "retire"}
    }
    # Flat ``df_state`` bridge column names (not YAML schema fields; see site.py / _forcing.py).
    return tuple(sorted(yaml_keys | {"obs_sm_depth", "obs_sm_smcap"}))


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
def spellings_of(
    owner: str | None, canonical: str, *, include_retired: bool = False
) -> tuple[str, ...]:
    """Return the requested name first, followed by its ledger spellings.

    Follow rename/alias chains, including guarded names used by migration
    handlers. An owner selects its own events; ``None`` combines all owners.
    Fold targets use dotted paths rather than bare child names.
    Retired fields are opt-in for historical readers.
    """
    selected = owners() if owner is None else (owner,)
    alternatives: set[str] = set()
    for name in selected:
        replayed = _replay(
            name, CURRENT_SCHEMA_VERSION, "." in canonical, own_only=True
        )
        identity = replayed.fields.get(canonical)
        if identity is None:
            continue
        alternatives.update(
            spelling
            for spelling, field in replayed.fields.items()
            if field == identity
            and (include_retired or replayed.names.get(spelling) is not None)
        )
    return (canonical, *sorted(alternatives - {canonical}))


@cache
def old_spellings(
    owner: str, version: str = CURRENT_SCHEMA_VERSION
) -> dict[str, str]:
    """Map every older spelling of a field of *owner* to its name at *version*.

    The renames the ledger records for *owner*
    (and the classes it inherits from), followed to that name, without
    the live public aliases, which the physics families fold first, and
    without retired spellings. It includes the spellings of fields that
    value-dependent handler code moves (``output_file``, the soil ``depth``;
    the ``guard`` column names them), which no reader may rename by key. A
    folded field maps to its flat name
    (``rcmethod`` -> ``capacitance``); the fold that moves it into its block
    is handler code.
    """
    public = _replay(owner, version, False).public
    return {
        spelling: name
        for spelling, name in renames_for(owner, version).items()
        if spelling not in public
    }


@cache
def names_in(owner: str, version: str) -> dict[str, str]:
    """Map today's name of each field renamed since *version* to its name then.

    A folded field is under its dotted path.
    """
    names: dict[str, str] = {}
    later: set[str] = set()
    for event in step(version, CURRENT_SCHEMA_VERSION, owner):
        if event.old and event.old not in later:
            today = name_at(owner, event.old)
            if today not in {None, event.old}:
                names.setdefault(today, event.old)
        if event.new:
            later.add(event.new)
    return names


@cache
def fold_targets(owner: str) -> dict[str, tuple[str, ...]]:
    """Return each written fold source and its target path from the ledger."""
    return {
        event.old: tuple(event.new.split("."))
        for event in EVENTS
        if event.owner == owner and event.kind == "fold" and event.old and event.new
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


@cache
def renames_between(
    owner: str,
    v_from: str,
    v_to: str,
    *,
    include_guards: frozenset[str] = frozenset(),
) -> tuple[tuple[str, str], ...]:
    """Return the renames of *owner* after *v_from* up to *v_to*.

    An ``accept`` dated in the window counts as a rename: the upgrade writes
    the accepted spelling as the field's name.

    The pairs come one hop each, in the order they apply, so applying them
    one by one takes a *v_from* spelling to its *v_to* name. Apply each with
    :func:`rename_key`, which refuses a hop whose target is already held
    rather than keep one value and drop the other. A round trip is left out:
    a hop ``a -> b`` that a later hop ``b -> a`` reverts, with nothing
    renaming ``b`` in between, renamed a field only to rename it back
    (``daylight_control`` in 2026.5), so only the reverting hop is kept, for
    documents that still spell ``b``. A rename that names a ``guard`` is left
    to its handler unless that guard is explicitly named in *include_guards*
    (for guards whose value conversion runs in a separate schema hop).
    """
    hops = [
        (event.old, event.new)
        for event in step(v_from, v_to, owner)
        if event.kind in {"rename", "accept"}
        and (event.guard is None or event.guard in include_guards)
    ]
    reverted = set()
    for index, (old, new) in enumerate(hops):
        for back_old, back_new in hops[index + 1 :]:
            if back_old == new:
                if back_new == old:
                    reverted.add(index)
                break
    return tuple(hop for index, hop in enumerate(hops) if index not in reverted)


def first_renames(
    owner: str,
    v_from: str,
    v_to: str,
    ref: str | None = None,
    *,
    include_guards: frozenset[str] = frozenset(),
) -> tuple[tuple[str, str], ...]:
    """Return the first rename after *v_from* of each *v_from* name.

    One pair per field of *owner* that *v_from* knows and that is renamed in
    the window: its *v_from* name and the next name it takes. Later hops are
    left out. With *ref*, only that change's renames count (``"#1256"`` is
    Category 1 of the naming sweep, which the converter applies on its own
    step), so a field the change did not rename gives no pair. Guarded events
    are skipped unless named in *include_guards*.
    """
    known = _replay(owner, v_from, True).names
    pairs: dict[str, str] = {}
    for event in step(v_from, v_to, owner):
        if (
            event.kind == "rename"
            and (event.guard is None or event.guard in include_guards)
            and event.old not in pairs
            and known.get(event.old) == event.old
        ):
            pairs[event.old] = event.new if ref in {None, event.ref} else ""
    return tuple((old, new) for old, new in pairs.items() if new)


@cache
def retired_between(owner: str, v_from: str, v_to: str) -> tuple[tuple[str, str], ...]:
    """Return ``(spelling, reason)`` for unguarded fields retired in *(v_from, v_to]*.

    Includes the retired field name and every earlier spelling of that field
    known up to *v_to*, each paired with the retirement reason recorded in
    the ledger. Guarded retirements stay with their value-checking handlers.
    """
    retired_targets = {
        event.old: event.reason
        for event in step(v_from, v_to, owner)
        if event.kind == "retire" and event.guard is None
    }
    if not retired_targets:
        return ()
    after = _replay(owner, v_to, True)
    retired_fields = {
        after.fields[target] for target in retired_targets if target in after.fields
    }
    seen: set[str] = set()
    result: list[tuple[str, str]] = []
    for target, reason in retired_targets.items():
        if target not in seen:
            seen.add(target)
            result.append((target, reason))
    for spelling, field_id in after.fields.items():
        if (
            field_id in retired_fields
            and spelling not in seen
            and spelling in after.reasons
        ):
            seen.add(spelling)
            result.append((spelling, after.reasons[spelling]))
    return tuple(result)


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
    steps: tuple[object, ...] = dataclass_field(default=(), compare=False, repr=False)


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
    # A retired alias still outranks the internal spelling it exposed.
    if role == ROLE_UNKNOWN and spelling in _replay(owner, _LINEAGE[-1], True).public:
        role = ROLE_PUBLIC
    if shape == SHAPE_NESTED and role == ROLE_UNKNOWN:
        block, leaf = spelling.split(".", 1)
        if block in _reused_blocks(owner) and leaf in folded_leaves(owner, block):
            # Legacy leaves inside the block inherit the flat rename history.
            spelling = leaf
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


Steps = tuple[object, ...]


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


class NodeToday(typing.NamedTuple):
    """A model node of a document, with its class and its place in today's layout."""

    owner: str
    node: Mapping
    place: Steps | None


def nodes_today(document: object) -> dict[Steps, NodeToday]:
    """Map the keys that reach each model node, as written, to what it is today.

    The place is ``None`` inside a field that has since been retired.
    """
    found: dict[Steps, NodeToday] = {}
    for owner, _, node, steps, _ in _walk(document):
        found[steps] = NodeToday(owner, node, place_today(found, steps)[1] if steps else ())
    return found


def place_today(nodes: Mapping[Steps, NodeToday], steps: Steps) -> tuple[Steps, Steps | None]:
    """Return the field that holds *steps*, and where today's layout has *steps*.

    *nodes* are the :func:`nodes_today` of the document. The field is the key
    of the innermost model node on the way; what lies below it keeps its keys.
    The place is ``None`` for a field that has been retired.
    """
    depth = next(end for end in range(len(steps) - 1, -1, -1) if steps[:end] in nodes)
    owner, node, place = nodes[steps[:depth]]
    key = str(steps[depth])
    is_block = is_fold_block_mapping(owner, key, node.get(steps[depth]))
    name = key if is_block else name_at(owner, key)
    if place is not None:
        place = None if name is None else (*place, *name.split("."), *steps[depth + 1 :])
    return steps[: depth + 1], place


@cache
def _places() -> tuple[dict[tuple[str, ...], str], frozenset[tuple[str, ...]]]:
    """Return the class at each container path, and every prefix of a path."""
    classes = dict(containers())
    prefixes = {path[:end] for path in classes for end in range(len(path) + 1)}
    return classes, frozenset(prefixes)


def _walk(
    document: object,
    prune: frozenset[tuple[str, str]] = frozenset(),
) -> typing.Iterator[tuple[str, str, dict, Steps, tuple[int, ...]]]:
    """Yield each model node with the keys that reach it and its file place.

    ``steps`` are the mapping keys and list indexes taken from the root;
    ``place`` gives the position of each of them in its container, so
    comparing places compares positions in the file. The walk follows only
    the container paths of today's layout, so its depth is bounded even for
    a document with a recursive YAML alias. It does not enter the value of a
    key ``k`` of a node of class ``c`` when ``(c, k)`` is in *prune*.
    """
    yield from _walk_in(document, (), "", (), (), prune)


def _walk_in(
    node: object,
    path: tuple[str, ...],
    where: str,
    steps: Steps,
    place: tuple[int, ...],
    prune: frozenset[tuple[str, str]],
) -> typing.Iterator[tuple[str, str, dict, Steps, tuple[int, ...]]]:
    classes, prefixes = _places()
    if isinstance(node, Mapping):
        owner = classes.get(path)
        if owner is not None:
            yield owner, where, node, steps, place
        for position, (key, child) in enumerate(list(node.items())):
            if (owner, key) in prune:
                continue
            for step in (_field_step(owner, key), "{}"):
                if step != "[]" and (*path, step) in prefixes:
                    yield from _walk_in(
                        child,
                        (*path, step),
                        _join(where, str(key)),
                        (*steps, key),
                        (*place, position),
                        prune,
                    )
                    break
    elif isinstance(node, (list, tuple)) and (*path, "[]") in prefixes:
        for index, child in enumerate(list(node)):
            yield from _walk_in(
                child,
                (*path, "[]"),
                f"{where}[{index}]",
                (*steps, index),
                (*place, index),
                prune,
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


def _clash_in(node: dict, owner: str, keys: list[str], where: str, steps: Steps = ()) -> SpellingClash:
    spellings = spellings_by_age(owner, keys)
    name = name_at(owner, keys[0], _LINEAGE[-1])
    return SpellingClash(owner, name or spellings[0].spelling, spellings, where, steps)


@cache
def _reused_blocks(owner: str) -> frozenset[str]:
    """Return *owner*'s fold blocks whose key was once a field's own spelling.

    ``stebbs`` was the 0/1/2 switch before a fold made it the STEBBS block,
    so a key alone cannot say which of the two a mapping under it is.
    """
    names = _replay(owner, _LINEAGE[-1], True).names
    blocks = {name.split(".", 1)[0] for name in names.values() if name and "." in name}
    return frozenset(block for block in blocks if "." in (names.get(block) or ""))


@cache
def _same_quantity(owner: str) -> dict[str, str]:
    """Map each spelling of *owner* to one representative of its quantity.

    Two spellings stand for the same quantity only when an event the ledger
    records without a guard joins them: a rename, an alias, an accepted
    spelling, or a fold into a block whose key is new (``forcing_file`` ->
    ``forcing.file``). A guarded event (``depth`` -> ``layer_depth``, a
    sensor depth in mm against a layer thickness in m) joins nothing: the
    two spellings are different quantities, left to the step that moves the
    value. A field folded into a block whose key was a field's spelling
    (``stebbs``) is left out with all its spellings, flat ones included
    (``capacitance``, ``rcmethod``): the converter's STEBBS step judges them
    (:func:`_reused_blocks`).
    """
    parent: dict[str, str] = {}

    def root(spelling: str) -> str:
        while parent.setdefault(spelling, spelling) != spelling:
            spelling = parent[spelling]
        return spelling

    reused = _reused_blocks(owner)
    scope = _scope(owner)
    into_reused: set[str] = set()
    for event in _ordered():
        if event.owner not in scope or not event.old or not event.new:
            continue
        if event.kind == "fold" and event.new.split(".", 1)[0] in reused:
            into_reused.add(event.old)
            continue
        if event.guard or event.kind not in {"rename", "alias", "accept", "fold"}:
            continue
        parent[root(event.old)] = root(event.new)
    left = {root(spelling) for spelling in into_reused}
    return {
        spelling: root(spelling) for spelling in parent if root(spelling) not in left
    }


def _spellings_written(owner: str, key: object, value: object) -> list[str]:
    """Return the spellings *key* (holding *value*) writes in a mapping of *owner*.

    A mapping under the key of a fold block whose key is new (``forcing``)
    writes each of its keys as ``<key>.<leaf>``; any other key writes
    itself. A key that itself contains a dot is no spelling: the dotted form
    is reserved for a key inside a block.
    """
    if not isinstance(key, str):
        return []
    blocks = {
        spelling.split(".", 1)[0]
        for spelling in _same_quantity(owner)
        if "." in spelling
    }
    if key in blocks and isinstance(value, Mapping):
        return [f"{key}.{leaf}" for leaf in value if isinstance(leaf, str)]
    return [key] if "." not in key else []


def _fields_in(owner: str, node: dict) -> dict[str, list[str]]:
    """Group the keys of *node*, a mapping of *owner*, by the quantity each names.

    A key names a quantity only by the ledger's unguarded events
    (:func:`_same_quantity`), read by name; a value is read only to see
    whether a fold block's key holds a mapping (:func:`_spellings_written`).
    A key the ledger joins to nothing names nothing, so an unknown key
    inside a block (``forcing.forcing_file``) is no spelling, and nor is the
    key of a block that was once a field's spelling (``stebbs``). Spellings
    come in the order the mapping holds them.
    """
    same = _same_quantity(owner)
    reused = _reused_blocks(owner)
    groups: dict[str, list[str]] = {}
    for key, value in node.items():
        if key in reused:
            continue
        for spelling in _spellings_written(owner, key, value):
            if spelling in same:
                groups.setdefault(same[spelling], []).append(spelling)
    return groups


@cache
def _pruned() -> frozenset[tuple[str, str]]:
    """Return the ``(class, key)`` pairs whose values the clash check leaves out.

    A pair names a key of one class, so ``("ModelPhysics", "stebbs")`` leaves
    out ``model.physics.stebbs`` only, not a site's ``properties.stebbs``.
    """
    return frozenset(
        (owner, block) for owner in owners() for block in _reused_blocks(owner)
    )


def find_spelling_clashes(document: object) -> tuple[SpellingClash, ...]:
    """Return every field that one model node of *document* spells more than once.

    The one check that a document holds one spelling per field. Each model
    node (:func:`nodes`) is read as written, in document order; its keys are
    grouped by the quantity they name (:func:`_fields_in`): spellings that
    the ledger's unguarded renames, aliases, accepted spellings and folds
    join, whatever their ages, retired fields included, and a field a fold
    moved into a new block (``forcing_file`` beside ``forcing.file``). Two
    spellings a guarded event joins are different quantities and are not a
    clash. The ``model.physics.stebbs`` key and everything under it are
    left to the converter's STEBBS step and the model (:func:`_reused_blocks`,
    :func:`_pruned`); a site's ``sites[].properties.stebbs`` is checked. It needs no schema label. The clashes come in the order the file holds them: by
    the place of the first of their keys, so a clash inside a nested node
    written before a sibling clash of the enclosing node comes first.
    """
    found = [
        (_spelling_place(node, place, keys), _clash_in(node, owner, keys, where, steps))
        for owner, where, node, steps, place in _walk(document, _pruned())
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


def node_clashes(node: dict, owner: str, where: str = "", *, steps: Steps = ()) -> tuple[SpellingClash, ...]:
    """Return every field that *node*, one mapping of *owner*, spells twice.

    The check :func:`find_spelling_clashes` runs on each node, for handler
    code that moves a field out of a mapping or into a block (a fold, a
    block lifted to a new key) and must not choose between two values.
    """
    return tuple(
        _clash_in(node, owner, keys, where, steps)
        for keys in _fields_in(owner, node).values()
        if len(keys) > 1
    )


def reused_block_clashes(
    owner: str, location: str, node: dict, *, schema: str, steps: Steps = ()
) -> list[SpellingClash]:
    """Group flat and nested leaf aliases omitted by the generic ledger scan.

    Include the nested owner's own aliases, even after retirement. The
    legacy scalar switch still does not participate in the leaf scan.
    """
    clashes = []
    for block in _reused_blocks(owner):
        nested = node.get(block)
        is_block = is_fold_block_mapping(owner, block, nested)
        switches = [
            key for key in spellings_of(owner, block, include_retired=True)
            if key in node and not (is_block and key == block)
        ]
        # The dev24 compatibility handler still consumes STEBBS master
        # aliases after the original fold. Later readers treat them as extras.
        if switches and (is_block or len(switches) > 1) and any(
            event.owner == owner and event.kind == "fold" and event.old == block
            and precedes(schema, "2026.6.dev25" if event.guard == "stebbs_master_toggle" else event.at)
            for event in EVENTS
        ):
            if is_block:
                switches.append(f"{block}.enabled" if "enabled" in nested else block)
            clashes.append(_clash_in(node, owner, switches, location, steps))
        if not is_block:
            nested = {}
        elif owner == "ModelPhysics" and block == "stebbs":
            clashes.extend(node_clashes(
                nested, "StebbsPhysics", _join(location, block), steps=(*steps, block)
            ))
        groups: dict[str, list[str]] = {}
        for spelling, leaf in folded_leaves(owner, block, own_only=True).items():
            if spelling in node:
                groups.setdefault(leaf, []).append(spelling)
            if spelling in nested:
                groups.setdefault(leaf, []).append(f"{block}.{spelling}")
        for leaf, names in groups.items():
            if len(names) > 1:
                ranked = spellings_by_age(owner, names)
                clashes.append(SpellingClash(owner, f"{block}.{leaf}", ranked, location, steps))
    return clashes


def is_fold_block_mapping(owner: str, key: str, value: object) -> bool:
    """Return whether *value* under *key* of *owner* is a reused fold block.

    For a reused fold block key such as ``("ModelPhysics", "stebbs")``, a
    mapping that holds only a ``RefValue`` scalar wrapper (``value`` with
    optional ``ref``/``units``) is the legacy scalar switch; any other
    mapping (including ``{"parameters": {"value": 2}}``, ``{"enabled": False}``
    or an empty mapping) is the nested block.
    """
    if key not in _reused_blocks(owner) or not isinstance(value, Mapping):
        return False
    return not ("value" in value and set(value) <= {"value", "ref", "units"})


def _guard(node: dict, owner: str, spelling: str, extra: str, where: str) -> None:
    """Refuse when *node* holds another spelling of *spelling*'s quantity.

    Groups keys through :func:`_fields_in` (so every same-quantity spelling
    already present in *node* is caught). For spellings excluded from
    :func:`_same_quantity` because they fold into a reused block (such as flat
    STEBBS switches on ``ModelPhysics``), checks other flat keys in *node*
    that share the same ledger field identity (ignoring a reused fold block
    mapping itself). Also checks *extra* (the target key a rename writes)
    directly when *extra* is present and not a reused fold block mapping.
    """
    same = _same_quantity(owner)
    group_key = same.get(spelling)
    if group_key is not None:
        held = list(_fields_in(owner, node).get(group_key, []))
    else:
        fields = _replay(owner, _LINEAGE[-1], True).fields
        target_field = fields.get(spelling)
        held = (
            [
                key
                for key, value in node.items()
                if isinstance(key, str)
                and fields.get(key) == target_field
                and not is_fold_block_mapping(owner, key, value)
            ]
            if target_field is not None
            else []
        )
    if spelling not in held:
        held = [spelling, *held]
    if (
        extra in node
        and extra not in held
        and not is_fold_block_mapping(owner, extra, node[extra])
    ):
        held.append(extra)
    if len(held) > 1:
        raise SpellingClashError(where, (_clash_in(node, owner, held, where),))


def rename_key(node: dict, owner: str, old: str, new: str, where: str = "") -> bool:
    """Rename key *old* to *new* in *node*, a mapping of *owner*, in place.

    The one way a converter applies a ledger rename. The new key takes the
    old key's place in the mapping. A rename never overwrites or drops a
    value: when *node* holds any other spelling of the same quantity (or
    already holds *new* as a non-block value), :class:`SpellingClashError`
    names them all and nothing changes. When *new* holds a reused fold block
    mapping (``stebbs`` block beside flat ``stebbs_method``), *node* is still
    checked for other flat aliases of *old*, and if none clash *old* is left
    in place for the fold handler. Returns whether a rename happened.
    """
    if old not in node:
        return False
    _guard(node, owner, old, new, where)
    if new in node and is_fold_block_mapping(owner, new, node[new]):
        return False
    items = list(node.items())
    node.clear()
    node.update((new if key == old else key, value) for key, value in items)
    return True


def drop_key(node: dict, owner: str, spelling: str, where: str = "") -> bool:
    """Remove the retired field *spelling* from *node*, a mapping of *owner*.

    The one way a converter drops a field the ledger retired. Like
    :func:`rename_key`, it never chooses between two values: when another key
    of *node* spells the same quantity, :class:`SpellingClashError` names
    them all and nothing is removed. Returns whether a key was removed.
    """
    if spelling not in node:
        return False
    _guard(node, owner, spelling, spelling, where)
    node.pop(spelling)
    return True
