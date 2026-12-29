"""Read and write rules as they stand in the data files of ``data_model.rules``.

A file holds a list of rules, each a block of fixed entries and nothing else::

    - name: roughness_length_below_displacement
      issue: 3600
      sheet: 2
      condition: z0m_in < zdm_in
      message: ...
      gives: doubt
      source: ...
      passes:
      - {z0m_in: 1.9, zdm_in: 14.2}
      fails:
      - {z0m_in: 9, zdm_in: 8}

``when``, ``yardstick`` and ``skips`` may be added. ``issue`` and ``sheet`` say where
the rule was confirmed, and such a rule has its plain ``words`` too, with ``not_when``,
``differs`` and ``called`` where there is something to say;
``core.rule`` describes the entries. Such a file is data:
it cannot hold code, and whatever else stands in it is refused rather than passed over.
"""

from __future__ import annotations

from collections.abc import Iterable, Mapping, Sequence
import hashlib
import json
import math
from typing import TYPE_CHECKING, Any

import yaml

from .rule import Rule

if TYPE_CHECKING:
    from importlib.resources.abc import Traversable

__all__ = ["RuleFileError", "fingerprint", "read_blocks", "read_rules", "write_block"]

_TEXTS = ("name", "words", "condition", "when", "message", "gives", "source")
#: Entries that hold a list of texts, and what the texts are.
_LISTS = {"not_when": "texts", "differs": "texts", "yardstick": "names"}
_NUMBERS = ("issue", "sheet")
_EXAMPLES = ("passes", "fails", "skips")
#: Every entry that a block may have, in the order in which it is written.
ENTRIES = (
    "name",
    *_NUMBERS,
    "words",
    "differs",
    "not_when",
    "called",
    "condition",
    "when",
    "yardstick",
    "message",
    "gives",
    "source",
    *_EXAMPLES,
)
_OPTIONAL = {*_NUMBERS, *_LISTS, "words", "called", "when", "skips"}
_WIDTH = 80


class RuleFileError(ValueError):
    """A rule file holds something other than well-formed rules."""


class _Strict(yaml.SafeLoader):
    """A reader that refuses what would change or repeat an entry unseen."""

    def compose_node(self, parent: Any, index: Any) -> Any:
        if self.check_event(yaml.AliasEvent):
            raise RuleFileError("a rule file has no '*' references")
        return super().compose_node(parent, index)

    def construct_mapping(self, node: Any, deep: bool = False) -> dict[Any, Any]:
        keys = [self.construct_object(key, deep=True) for key, _ in node.value]
        if odd := [key for key in keys if not isinstance(key, str)]:
            raise RuleFileError(f"{odd[0]!r} is no name; put it in quotes")
        if twice := [key for key in keys if keys.count(key) > 1]:
            raise RuleFileError(f"{twice[0]!r} is given twice")
        return super().construct_mapping(node, deep)


class _Plain(yaml.SafeDumper):
    """A writer that puts long texts on several lines."""

    def represent_text(self, text: str) -> Any:
        style = ">" if len(text) > _WIDTH - 20 else None
        return self.represent_scalar("tag:yaml.org,2002:str", text, style=style)


_Plain.add_representer(str, _Plain.represent_text)


def _canonical(block: Mapping[str, Any]) -> str:
    """Return the content of a block as one text, whatever the order of its entries."""
    return json.dumps(block, sort_keys=True, allow_nan=False)


def fingerprint(block: Mapping[str, Any]) -> str:
    """Return a text that changes with any change to the content of a block."""
    return hashlib.sha256(_canonical(block).encode()).hexdigest()


def _refuse_no_number(block: Mapping[str, Any]) -> None:
    """Refuse infinity and "not a number", and say in which entry of which rule."""

    def held(entry: Any) -> list[float]:
        inside = entry.values() if isinstance(entry, Mapping) else entry
        if isinstance(inside, float):
            return [] if math.isfinite(inside) else [inside]
        if isinstance(inside, str) or not isinstance(inside, Iterable):
            return []
        return [found for part in inside for found in held(part)]

    for entry, value in block.items():
        if found := held(value):
            raise RuleFileError(
                f"rule {block.get('name')!r}: {entry} has the value {found[0]}, which "
                "no configuration can use; give an ordinary number"
            )


def read_blocks(text: str, where: str) -> list[dict[str, Any]]:
    """Return the blocks that a rule file holds.

    Parameters
    ----------
    text : str
        The content of the file.
    where : str
        What to call the file in an error.

    Raises
    ------
    RuleFileError
        For anything but a list of blocks, and for values that are no plain data.
    """
    try:
        blocks = (
            yaml.load(text, Loader=_Strict) or []
        )  # A safe loader: plain data only.
        if not isinstance(blocks, list) or not all(isinstance(b, dict) for b in blocks):
            raise RuleFileError("a rule file is a list of blocks")
        for block in blocks:
            _refuse_no_number(block)
        _canonical({"all": blocks})
    except (yaml.YAMLError, TypeError, ValueError) as error:
        raise RuleFileError(f"{where}: {error}") from None
    return blocks


def rule_of(block: Mapping[str, Any], where: str) -> Rule:
    """Return the rule that a block states.

    Raises
    ------
    RuleFileError
        For an entry that is unknown, missing or of the wrong kind, and for a rule
        that ``Rule`` itself refuses.
    """
    try:
        _refuse_no_number(block)
    except RuleFileError as error:
        raise RuleFileError(f"{where}: {error}") from None
    where = f"{where}: rule {block.get('name')!r}"
    if unknown := sorted(set(block) - set(ENTRIES)):
        raise RuleFileError(f"{where} has the unknown entry {unknown[0]!r}")
    if missing := [e for e in ENTRIES if e not in block and e not in _OPTIONAL]:
        raise RuleFileError(f"{where} has no {missing[0]}")
    for entry, value in block.items():
        if entry in _TEXTS:
            fits, wanted = isinstance(value, str), "a text"
        elif entry in _NUMBERS:
            fits, wanted = type(value) is int and value > 0, "a number from 1"
        elif entry in _LISTS:
            fits = isinstance(value, list) and all(isinstance(v, str) for v in value)
            wanted = f"a list of {_LISTS[entry]}"
        elif entry == "called":
            fits = isinstance(value, dict) and all(
                isinstance(v, str) and v.strip() for v in value.values()
            )
            wanted = "names, each with the words for it"
        else:
            fits = isinstance(value, list) and all(isinstance(v, dict) for v in value)
            wanted = "a list of examples"
        if not fits:
            raise RuleFileError(f"{where}: {entry} has to be {wanted}")
    try:
        return Rule(**block)
    except ValueError as error:
        raise RuleFileError(f"{where}: {error}") from None


def read_folder(folder: Traversable) -> list[dict[str, Any]]:
    """Return the blocks of all rule files in *folder*, file by file."""
    held = sorted(folder.iterdir(), key=lambda file: file.name)
    return [
        block
        for file in held
        if file.name.endswith((".yml", ".yaml"))
        for block in read_blocks(file.read_text(encoding="utf-8"), file.name)
    ]


def read_rules(folder: Traversable) -> tuple[Rule, ...]:
    """Return the rules of all rule files in *folder*."""
    return tuple(rule_of(block, "rules") for block in read_folder(folder))


def write_block(block: Mapping[str, Any] | Sequence[Mapping[str, Any]]) -> str:
    """Return a block, or several, as it stands in a rule file."""
    blocks = [block] if isinstance(block, Mapping) else block
    texts = [
        yaml.dump(
            [{entry: held[entry] for entry in ENTRIES if entry in held}],
            Dumper=_Plain,
            sort_keys=False,
            width=_WIDTH,
        )
        for held in blocks
    ]
    return "\n".join(texts)
