"""Read the rules that stand as data in the YAML files of ``supy.data_model.rules``.

A file holds a list of rules, each with these entries and nothing else::

    - name: roughness_length_below_displacement
      condition: z0m_in < zdm_in
      message: ...
      gives: doubt
      code: value.wrong_order
      category: SITE
      source: ...
      passes:
      - {z0m_in: 1.9, zdm_in: 14.2}
      fails:
      - {z0m_in: 9, zdm_in: 8}

``code`` and ``category`` say what kind of fault the report shows. A rule that is written
in this way is reported, and nothing else has to know of it.

More can be added: ``when``, which says where the rule applies, ``judged_where`` for a
value that the model also reads in runs that do not need it, ``yardstick`` with the values
that serve only as a comparison, and ``skips`` with examples in which the rule is not
judged. Three are about the report: ``suggestion`` says what to do in one sentence,
``reported_as`` under which id the rule is reported, and ``reported_at`` which value is
pointed at. ``core.rule.Rule`` describes the entries. Whatever else stands in a file is
refused, not passed over, and so is what YAML would change or repeat unseen.
"""

from __future__ import annotations

from collections.abc import Generator, Iterator
from contextlib import contextmanager
from dataclasses import MISSING, fields
from importlib.resources import files
import math
import re
from typing import TYPE_CHECKING, Any

import yaml

from .rule import Rule, RuleError

if TYPE_CHECKING:
    from importlib.resources.abc import Traversable

__all__ = ["read_rules", "rules_in"]

_ENTRIES = tuple(entry.name for entry in fields(Rule))
_OPTIONAL = {entry.name for entry in fields(Rule) if entry.default is not MISSING}
_EXAMPLES = ("passes", "fails", "skips")
_TEXT = "tag:yaml.org,2002:str"
#: What is no text without quotes. YAML takes 012 for 10, 1:30 for 90 and on for true.
_AS_WRITTEN = re.compile(
    r"-?(0|[1-9][0-9]*)(\.[0-9]+)?([eE][-+]?[0-9]+)?|true|false|null"
)


@contextmanager
def _named(where: str) -> Generator[None]:
    """Turn whatever is wrong with the text of a file into an error that says where."""
    try:
        yield
    except (yaml.YAMLError, ValueError, RecursionError) as error:
        raise RuleError(f"{where}: {error}") from None


def _nodes(node: yaml.Node) -> Iterator[yaml.Node]:
    """Yield *node* and all that stands in it, what ``*`` repeats each time again."""
    yield node
    if isinstance(node, yaml.MappingNode):
        for pair in node.value:
            for part in pair:
                yield from _nodes(part)
    elif isinstance(node, yaml.SequenceNode):
        for part in node.value:
            yield from _nodes(part)


def _check_scalar(node: yaml.ScalarNode, tag: str) -> None:
    """Refuse what YAML would read as something else than it says."""
    is_text = node.style is not None or not _AS_WRITTEN.fullmatch(node.value)
    if is_text != (tag == _TEXT):
        raise RuleError(
            f"{node.value!r} cannot be read safely: write a number as 0.005 or 5.0e-3, "
            "yes or no as true or false, nothing as null, and put a text in quotes"
        )
    if not is_text and tag.endswith(("int", "float")) and math.isinf(float(node.value)):
        raise RuleError(f"{node.value} is no ordinary number")
    end = node.end_mark
    if node.style is None and re.match(r"[ \t]+#", end.buffer[end.pointer :]):
        raise RuleError(
            f"what stands after # is lost behind {node.value!r}: put the text in "
            "quotes or below >-, or the comment on a line of its own"
        )


def _check_nodes(rule: yaml.Node, loader: yaml.SafeLoader, seen: set[int]) -> None:
    """Refuse tags, references, keys that are no text or come twice, and odd values.

    *seen* holds the nodes of the file met so far. A reference is a node met again.
    """
    for node in _nodes(rule):
        if id(node) in seen:
            raise RuleError("a rule file has no '*' references")
        seen.add(id(node))
        is_scalar = isinstance(node, yaml.ScalarNode)
        plain = is_scalar and node.style is None
        tag = loader.resolve(type(node), node.value, (plain, not plain))
        if node.tag != tag:
            raise RuleError("a rule file has no '!' tags")
        if is_scalar:
            _check_scalar(node, tag)
        elif isinstance(node, yaml.MappingNode):
            keys = [key.value for key, _ in node.value if key.tag == _TEXT]
            if len(keys) < len(node.value):
                raise RuleError("a key is no name; put it in quotes")
            if twice := [key for key in keys if keys.count(key) > 1]:
                raise RuleError(f"{twice[0]!r} is given twice")


def _rule(block: Any) -> Rule:
    """Return the rule that a block states."""
    if not isinstance(block, dict):
        raise RuleError("it is no block of entries")
    if unknown := [entry for entry in block if entry not in _ENTRIES]:
        raise RuleError(f"there is no entry {unknown[0]!r}")
    for entry in _ENTRIES:
        if entry not in block:
            if entry in _OPTIONAL:
                continue
            raise RuleError(f"{entry} is missing")
        value = block[entry]
        if entry == "yardstick":
            if not isinstance(value, list) or not all(
                isinstance(e, str) for e in value
            ):
                raise RuleError(f"{entry} has to be a list of names")
        elif entry not in _EXAMPLES:
            if not isinstance(value, str):
                raise RuleError(f"{entry} has to be a text")
        elif not isinstance(value, list) or not all(isinstance(e, dict) for e in value):
            raise RuleError(f"{entry} has to be a list of examples")
    return Rule(**block)


def _called(node: yaml.Node, place: int) -> str:
    """Return what to call a rule in an error: its name, else its place in the file."""
    for key, value in node.value if isinstance(node, yaml.MappingNode) else ():
        if key.value == "name" and isinstance(value, yaml.ScalarNode):
            return f"rule {value.value!r}"
    return f"rule {place}"


def rules_in(text: str, where: str) -> tuple[Rule, ...]:
    """Return the rules in the text of a file.

    Parameters
    ----------
    text : str
        The content of the file.
    where : str
        What to call the file in an error.

    Raises
    ------
    RuleError
        For anything but well-formed rules. The message names the file and the rule.
    """
    found, seen = [], set()
    with _named(where):
        loader = yaml.SafeLoader(text)
        root = loader.get_single_node()
        if not isinstance(root, yaml.SequenceNode):
            raise RuleError("a rule file is a list of rules")
        for place, node in enumerate(root.value, start=1):
            with _named(_called(node, place)):
                _check_nodes(node, loader, seen)
                found.append(_rule(loader.construct_document(node)))
    return tuple(found)


def read_rules(folder: Traversable | None = None) -> tuple[Rule, ...]:
    """Return the rules of all files in *folder*, by default those of the package.

    Raises
    ------
    RuleError
        As for :func:`rules_in`, for two rules of one name, and for a file that is
        neither ``.yml`` nor Python nor hidden.
    """
    folder = folder or files("supy.data_model.rules")
    found: dict[str, Rule] = {}
    for file in sorted(folder.iterdir(), key=lambda file: file.name):
        # Names with a dot in front are files of the system, such as .DS_Store.
        if file.name.startswith((".", "__pycache__")) or file.name.endswith(".py"):
            continue
        with _named(file.name):
            if not file.name.endswith(".yml"):
                raise RuleError("the name of a rule file ends in .yml")
            text = file.read_text(encoding="utf-8")
        for rule in rules_in(text, file.name):
            if rule.name in found:
                raise RuleError(f"{file.name}: rule {rule.name!r}: the name is taken")
            found[rule.name] = rule
    return tuple(found.values())
