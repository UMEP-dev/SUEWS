"""Collect written configuration conflicts before conversion or normalisation."""

from collections.abc import Mapping
from dataclasses import dataclass
from typing import Any

from . import field_names as ledger
from .field_names import (
    SpellingClash as LedgerSpellingClash,
    SpellingClashError as LedgerSpellingClashError,
    find_spelling_clashes as _find_ledger_spelling_clashes,
)
from .physics_families import find_spelling_clashes as _find_physics_spelling_clashes
from .physics_orthogonal import SpellingClashError


@dataclass(frozen=True)
class EntryClash:
    """Absolute written paths and both diagnostic views of one competition."""

    path: str | None
    keep: str | None
    removals: tuple[str, ...]
    error: SpellingClashError | LedgerSpellingClashError
    ledger_clash: LedgerSpellingClash | None = None


def check_entry_label(document):
    """Check label shape before a schema lookup or schema-dependent scan."""
    if isinstance(document, Mapping):
        label = document.get("schema_version")
        if label is not None and (isinstance(label, bool) or not isinstance(label, (str, int, float))):
            raise ValueError("schema_version must be a string or number")


def scan_entry_clashes(document: Any, *, schema: str) -> tuple[EntryClash, ...]:
    """Keep the loader's pair wording alongside the converter's ledger identity."""
    physics_clashes = _find_physics_spelling_clashes(document)
    ledger_clashes = list(_find_ledger_spelling_clashes(document))
    for owner, location, node in ledger.nodes(document):
        ledger_clashes.extend(ledger.reused_block_clashes(owner, location, node, schema=schema))
        # Guarded output renames distinguish the old string form. Two
        # mappings, however, compete for the same block.
        for event in ledger.EVENTS:
            if (
                event.owner == owner
                and event.guard == "output_file_string_form"
                and ledger.precedes(schema, "2026.6.dev25")
                and isinstance(node.get(event.old), Mapping)
                and isinstance(node.get(event.new), Mapping)
            ):
                ledger_clashes.append(
                    LedgerSpellingClash(
                        owner,
                        event.new,
                        ledger.spellings_by_age(owner, (event.old, event.new)),
                        location,
                    )
                )
    # Keep the loader's pair diagnostics unless the ledger can name
    # additional spellings of the same field in a single ranked issue.
    removed = {
        path.removesuffix(pair.remove) + removal
        for path, pair in physics_clashes
        for removal in pair.removals
    }
    paired = {}
    ranked = []
    for clash in ledger_clashes:
        paths = {f"{clash.location}.{sp.spelling}" for sp in clash.spellings}
        if paths <= removed:
            # A nested value already displaced every flat spelling.
            continue
        pairs = [
            (path, pair)
            for path, pair in physics_clashes
            if path in paths and path.removesuffix(pair.remove) + pair.keep in paths
        ]
        if pairs and len(paths) == 2:
            paired[pairs[0][0]] = clash
            continue
        for pair in pairs:
            physics_clashes.remove(pair)
        ranked.append(clash)
    found = []
    for path, pair in physics_clashes:
        prefix = path.removesuffix(pair.remove)
        found.append(EntryClash(
            path, prefix + pair.keep, tuple(prefix + key for key in pair.removals),
            pair, paired.get(path),
        ))
    for clash in ranked:
        prefix = clash.location + "." if clash.location else ""
        winner, *others = clash.spellings
        decided = winner.role in {"public", "newer"}
        removals = tuple(prefix + sp.spelling for sp in others) if decided else ()
        found.append(EntryClash(
            removals[0] if removals else clash.location or None,
            prefix + winner.spelling if decided else None,
            removals, LedgerSpellingClashError(clash.location, (clash,)), clash,
        ))
    return tuple(found)
