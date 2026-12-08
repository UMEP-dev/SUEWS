"""Each unguarded join in the field-name ledger joins one quantity (#2718).

``field_names._same_quantity`` treats two spellings as one field through the
ledger's unguarded ``rename``, ``alias``, ``accept`` and ``fold`` events.
``scripts/data_model/diff_configuration_schemas.py`` compares the two sides
of every such event in the configuration schemas of the releases and the
source tree and records a verdict in
``test/fixtures/field_names/quantity_verdicts.json``. A ``NEEDS GUARD``
verdict means the released schemas show the two sides differ in value type,
enumeration set or recorded unit; such an event must carry a guard, or be
listed with its evidence in ``scripts/data_model/quantity_accepted.json`` as
judged one quantity (verdict ``SAME (accepted)``). An accepted entry that no
longer matches an unguarded ``NEEDS GUARD`` row fails here.
"""

from collections import Counter
import hashlib
import json
from pathlib import Path

import pytest

from supy.data_model.core import field_names as fn

pytestmark = [pytest.mark.unit, pytest.mark.cfg, pytest.mark.contract("C-MIGRATE")]

_VERDICTS = (
    Path(__file__).parents[1] / "fixtures" / "field_names" / "quantity_verdicts.json"
)
_ACCEPTED = (
    Path(__file__).parents[2] / "scripts" / "data_model" / "quantity_accepted.json"
)
_JOINS = ("rename", "alias", "accept", "fold")
_REGENERATE = (
    "regenerate test/fixtures/field_names/quantity_verdicts.json with "
    "scripts/data_model/diff_configuration_schemas.py build (its docstring "
    "gives the recipe)"
)


def _table():
    return json.loads(_VERDICTS.read_text(encoding="ascii"))


def _key(item):
    if isinstance(item, dict):
        return (item["owner"], item["at"], item["kind"], item["old"], item["new"])
    return (item.owner, item.at, item.kind, item.old, item.new)


def _ledger():
    return {_key(event): event for event in fn.EVENTS if event.kind in _JOINS}


def test_the_table_covers_every_join_in_the_ledger():
    """One verdict per join event, so a new row cannot pass on a stale table."""
    recorded = Counter(_key(edge) for edge in _table()["edges"])
    current = Counter(_key(event) for event in fn.EVENTS if event.kind in _JOINS)
    assert recorded == current, _REGENERATE


def test_the_table_was_built_with_todays_guards():
    """The chains the verdicts follow stop at guards, so guards must match."""
    ledger = _ledger()
    stale = [
        _key(edge)
        for edge in _table()["edges"]
        if edge["guard"] != getattr(ledger.get(_key(edge)), "guard", None)
    ]
    assert stale == [], _REGENERATE


def test_the_table_names_its_snapshots():
    """Five releases, then the source tree, each with its export hash."""
    snapshots = _table()["snapshots"]
    assert [s["release"] for s in snapshots] == [
        "2025.10.15",
        "2025.11.20",
        "2026.1.28",
        "2026.4.3",
        "2026.6.5",
        "source",
    ]
    assert all(len(s["export_sha256"]) == 64 and s["commit"] for s in snapshots)
    assert all(s["pypi_cutoff"] for s in snapshots[:-1])


def test_no_unguarded_join_changes_type_unit_or_enumeration():
    """Every join the schemas show to change the quantity carries a guard."""
    ledger = _ledger()
    unguarded = [
        (
            _key(edge),
            [
                (
                    difference.get("old_snapshot"),
                    difference["differs_in"],
                    difference.get("old_summary", {}).get("type"),
                    difference.get("old_summary", {}).get("unit"),
                )
                for difference in edge["evidence"]["differences"]
            ][:1],
            {
                name: (summary["type"], summary["unit"])
                for name, summary in edge["evidence"]["new_first"]["summary"].items()
            },
        )
        for edge in _table()["edges"]
        if edge["verdict"] == "NEEDS GUARD" and not ledger[_key(edge)].guard
    ]
    assert unguarded == []


def _accepted():
    return json.loads(_ACCEPTED.read_text(encoding="ascii"))["entries"]


def test_the_table_was_built_with_todays_accepted_list():
    """A changed accepted list needs a rebuilt table."""
    recorded = _table()["accepted"]
    assert recorded["sha256"] == hashlib.sha256(_ACCEPTED.read_bytes()).hexdigest(), (
        _REGENERATE
    )


def test_no_accepted_entry_is_stale():
    """Each accepted entry is an unguarded row that still computes NEEDS GUARD."""
    assert _table()["accepted"]["stale"] == []
    ledger = _ledger()
    lines = {
        (row[0], row[1], row[2], row[3] or None, row[4] or None): number
        for number, row in enumerate(
            (
                line.split("\t")
                for line in fn.INVENTORY.read_text(encoding="utf-8").splitlines()
            ),
            start=1,
        )
        if number > 1
    }
    edges = {_key(edge): edge for edge in _table()["edges"]}
    stale = []
    for entry in _accepted():
        key = _key(entry)
        edge = edges.get(key) or {}
        event = ledger.get(key)
        checks = (
            event is not None and not event.guard,
            lines.get(key) == entry["line"],
            edge.get("verdict") == "SAME (accepted)",
            edge.get("computed") == "NEEDS GUARD",
            bool(entry["evidence"]),
        )
        if not all(checks):
            stale.append(key)
    assert stale == []
