"""Collect written configuration conflicts before conversion or normalisation."""

from collections.abc import Mapping
from dataclasses import dataclass
import math
import re
import sys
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
    steps: tuple[object, ...] = ()

    def target(self, path):
        """Append only schema-defined spellings to the authored traversal."""
        if isinstance(self.error, LedgerSpellingClashError):
            location = self.ledger_clash.location
            path = path.removeprefix(location + ".") if location else path
        return (*self.steps, *path.split("."))


SIGNATURE_KEYS = ("schema_version", "version", "config_version")


def has_non_list_sites(document: Mapping) -> bool:
    """Return whether site migrations cannot visit the supplied sites block."""
    return "sites" in document and not isinstance(document["sites"], list)


class EntryLabelError(ValueError):
    """Identify the authored key of a rejected version label."""

    def __init__(self, key: str, message: str) -> None:
        super().__init__(message)
        self.key: str = key


def signature_text(key, label):
    """Render a version without leaking numeric conversion errors."""
    if isinstance(label, float) and not math.isfinite(label):
        raise EntryLabelError(key, f"{key} must be finite")
    # Version parsing also converts digit runs in quoted labels to integers.
    if isinstance(label, str):
        limit = sys.get_int_max_str_digits()
        if limit and len(label) > limit and any(
            len(part) > limit for part in re.findall(r"[0-9]+", label)
        ):
            raise EntryLabelError(key, f"{key} contains too many digits")
        return label
    try:
        return str(label)
    except ValueError as exc:
        raise EntryLabelError(key, f"{key} cannot be represented as text") from exc


def check_entry_label(document):
    """Check label shape before a schema lookup or schema-dependent scan."""
    if isinstance(document, Mapping):
        label = document.get("schema_version")
        if label is not None and (isinstance(label, bool) or not isinstance(label, (str, int, float))):
            raise EntryLabelError("schema_version", "schema_version must be a string or number")
        for key in SIGNATURE_KEYS:
            value = document.get(key)
            if isinstance(value, (str, int, float)):
                signature_text(key, value)


def scan_entry_clashes(document: Any, *, schema: str) -> tuple[EntryClash, ...]:
    """Keep the loader's pair wording alongside the converter's ledger identity."""
    physics_clashes = _find_physics_spelling_clashes(document)
    ledger_clashes = list(_find_ledger_spelling_clashes(document))
    for owner, location, node, steps, _ in ledger._walk(document):
        ledger_clashes.extend(
            ledger.reused_block_clashes(owner, location, node, schema=schema, steps=steps)
        )
        # Only the legacy string form can be discarded beside output.
        for event in ledger.EVENTS:
            if (
                event.owner == owner
                and event.guard == "output_file_string_form"
                and event.old in node
                and not isinstance(node[event.old], str)
                and event.new in node
            ):
                ledger_clashes.append(
                    LedgerSpellingClash(
                        owner,
                        event.new,
                        ledger.spellings_by_age(owner, (event.old, event.new)),
                        location, steps,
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
            removals, LedgerSpellingClashError(clash.location, (clash,)), clash, clash.steps,
        ))
    return tuple(found)
