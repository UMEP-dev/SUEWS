"""Name the places where a document departs from a frozen release (gh#3058).

``frozen_schema.matching_releases`` only answers whether a document fits a
release. When none fits, ``closest_departures`` compares the document with
each candidate and returns the differences from the closest one, at their
paths in the document as written.

jsonschema reports a value that no form of a field accepts as one error
holding the errors of every form. The functions here keep the form the
value was evidently written in, and combine what the others would accept.
"""

from collections.abc import Iterable, Mapping
from dataclasses import dataclass, field
from datetime import date
from difflib import get_close_matches
from functools import lru_cache
from itertools import groupby
from typing import Any

from .frozen_schema import (
    _compiled_input_validator,
    _release_key,
    _ReleaseMatcher,
    _verified_inputs,
    folded_family,
)

_TYPE_NAMES = {
    "object": "a mapping",
    "array": "a list",
    "string": "text",
    "integer": "a whole number",
    "number": "a number",
    "boolean": "a true/false value",
    "null": "null",
}
# Errors about a value itself, as opposed to the contents of a container.
_VALUE_KEYWORDS = frozenset({"type", "enum", "const", "pattern"})
_SHOWN_VALUE_LENGTH = 60


@dataclass(frozen=True)
class Departure:
    """One place where a document differs from a release, with its problem code.

    *steps* are the keys and list indexes that *path* writes out. *meant* is
    the known name nearest to an unknown field, or ``None``.
    """

    path: str
    code: str
    detail: str
    steps: tuple = ()
    meant: str | None = None

    def __str__(self) -> str:
        """Return the line that names the place in a report."""
        return f"{self.path}: {self.detail}" if self.path else self.detail


@dataclass
class _Fault:
    """A departure before its path is written out; those of one place combine.

    A value that is not accepted has no *code* yet: it depends on what all
    forms of the field together accept. *known* holds the names a mapping
    accepts, for a field that is not one of them; *needs* the names of which
    a mapping lacks every one.
    """

    path: tuple
    instance: Any = None
    code: str | None = None
    detail: str = ""
    known: list = field(default_factory=list)
    names: list = field(default_factory=list)
    choices: list = field(default_factory=list)
    types: list = field(default_factory=list)
    needs: list = field(default_factory=list)

    @property
    def is_value(self) -> bool:
        return self.code is None

    @property
    def is_absent_field(self) -> bool:
        """Whether the last step of the path is the name of a missing field."""
        return self.code == "field.missing" and not self.needs

    @property
    def key(self) -> tuple:
        """What two forms must agree on to state the same fault."""
        return self.path, self.code, self.is_absent_field

    def absorb(self, other: "_Fault") -> None:
        for own, new in (
            (self.known, other.known),
            (self.names, other.names),
            (self.choices, other.choices),
            (self.types, other.types),
            (self.needs, other.needs),
        ):
            # True == 1, so compare the types of the choices as well.
            seen = {(type(item), item) for item in own}
            own.extend(item for item in new if (type(item), item) not in seen)

    def render(self) -> tuple[str, str]:
        """Return the problem code and the sentence that states the fault."""
        if self.code == "field.unknown":
            return self.code, f"unknown field{_nearest(self.path[-1], self.known)}"
        if self.needs:
            return self.code, f"needs one of the fields {', '.join(self.needs)}"
        if self.code is not None:
            return self.code, self.detail
        shown = _shown(self.instance)
        if self.names and isinstance(self.instance, str):
            return "scheme.unknown_name", (
                f"unknown scheme name {shown}{_nearest(self.instance, self.names)}; "
                f"valid names: {', '.join(self.names)}"
            )
        choices = [item for item in self.choices if type(item) is not bool]
        if any(type(item) is type(self.instance) for item in choices):
            allowed = self.names or [str(item) for item in choices]
            return "value.not_allowed", (
                f"{shown} is not an allowed value; use one of: {', '.join(allowed)}"
            )
        # Releases read true and false as 1 and 0; that is not worth offering.
        hidden = {"null", "boolean"} if "integer" in self.types else {"null"}
        expected = [_TYPE_NAMES[name] for name in self.types if name not in hidden]
        if self.names:
            expected.append(f"one of the names {', '.join(self.names)}")
        elif choices and not expected:
            expected.append(f"one of {', '.join(map(str, choices))}")
        return "value.wrong_type", (
            f"wrong type: expected {' or '.join(expected) or 'another value'}, got {shown}"
        )


def _shown(value: Any) -> str:
    if isinstance(value, Mapping):
        return "a mapping"
    if isinstance(value, list):
        return "a list"
    if value is None:
        return "null"
    if isinstance(value, date):
        return f"the date {value}"  # YAML reads an unquoted date as one.
    text = ascii(value)
    if len(text) > _SHOWN_VALUE_LENGTH:
        text = f"{text[:_SHOWN_VALUE_LENGTH]}..."
    return text


@lru_cache(maxsize=1024)
def _nearest_name(name: str, known: tuple[str, ...]) -> str | None:
    # The case of a scheme name does not count, and may be the only mistake in a field.
    folded = {item.lower(): item for item in known}
    close = get_close_matches(name, known, n=1) or [
        folded[item] for item in get_close_matches(name.strip().lower(), folded, n=1)
    ]
    return close[0] if close else None


def _nearest(name: str, known: Iterable[str]) -> str:
    match = _nearest_name(name, tuple(known))
    return f" (nearest known name: {match!r})" if match else ""


def _value_fault(error, path) -> _Fault:
    rule = error.validator_value
    if "x-supy-token" in error.schema:
        return _Fault(path, error.instance, names=[error.schema["x-supy-token"]])
    if error.validator == "type":
        types = [rule] if isinstance(rule, str) else list(rule)
        return _Fault(path, error.instance, types=types)
    if error.validator == "enum":
        return _Fault(path, error.instance, choices=list(rule))
    if error.validator == "const" and rule == {}:
        return _Fault(path, error.instance, types=["object"])
    if error.validator == "const":
        return _Fault(path, error.instance, choices=[rule])
    # The only patterns are those of text that reads as true or false.
    return _Fault(path, error.instance, types=["boolean"])


def _structure_faults(error, path) -> list[_Fault]:
    """Describe an error in a container, or a rule outside the value keywords."""
    if error.validator == "additionalProperties":
        known = list(error.schema.get("properties", {}))
        return [
            _Fault((*path, key), code="field.unknown", known=known)
            for key in error.instance
            if key not in known
        ]
    if error.validator == "required":
        # jsonschema reports each missing name in an error of its own.
        name = next(key for key in error.validator_value if error.message.startswith(repr(key)))
        return [_Fault((*path, name), code="field.missing", detail="required field is missing")]
    rule = error.validator_value
    if error.validator == "not" and rule.keys() == {"required"}:
        steps = list(error.absolute_schema_path)
        first = steps[steps.index("dependentSchemas") + 1]
        return [
            _Fault(
                (*path, rule["required"][0]),
                code="field.spelling_clash",
                detail=f"names the same field as {first!r}; keep one of them",
            )
        ]
    if error.validator == "not":
        if "value" in rule["properties"]:
            path, detail = (*path, "value"), "null is not allowed"
        else:
            detail = "the block needs at least one field besides 'ref'"
        return [_Fault(path, code="value.not_allowed", detail=detail)]
    if error.validator in {"minItems", "maxItems"}:
        bound = "at least" if error.validator == "minItems" else "at most"
        detail = f"expected {bound} {rule} entries, got {len(error.instance)}"
    elif error.validator == "minimum":
        detail = f"must be at least {rule}, got {_shown(error.instance)}"
    elif error.validator == "properties":
        # A rule that JSON Schema cannot state, about one value or the block.
        detail = error.message
        if not isinstance(error.instance, Mapping):
            detail += f", got {_shown(error.instance)}"
    else:
        detail = f"{_shown(error.instance)} is not accepted here"
    return [_Fault(path, code="value.invalid", detail=detail)]


def _faults(errors) -> list[_Fault]:
    """Describe jsonschema errors, one fault for each place and problem."""
    found: dict[tuple, _Fault] = {}
    for error in errors:
        path = tuple(error.absolute_path)
        if error.validator in {"anyOf", "oneOf"} and error.context:
            new = _union_faults(error, path)
        elif error.validator in _VALUE_KEYWORDS:
            new = [_value_fault(error, path)]
        else:
            new = _structure_faults(error, path)
        for fault in new:
            # One value fails its type and its choices; report it once.
            key = (fault.key, fault.detail)
            if key in found:
                found[key].absorb(fault)
            else:
                found[key] = fault
    return list(found.values())


def _forms(error) -> Iterable[list]:
    """Yield the errors of each form of a union, opening unions inside it."""
    for _, group in groupby(error.context, key=lambda item: item.relative_schema_path[0]):
        errors = list(group)
        nested = len(errors) == 1 and errors[0]
        if nested and nested.context and not nested.relative_path:
            yield from _forms(nested)
        else:
            yield errors


def _rejects(other: _Fault, fault: _Fault) -> bool:
    """Whether *other*, from another form, also refuses the name in *fault*."""
    if other.path == fault.path and fault.code == "field.unknown":
        return other.code == fault.code
    return fault.path[: len(other.path)] == other.path


def _union_faults(error, path) -> list[_Fault]:
    """Keep the form the value was written in; combine forms that say the same."""
    whole = _Fault(path, error.instance)
    fitting = []
    for errors in _forms(error):
        faults = _faults(errors)
        rejected = [fault for fault in faults if fault.is_value and fault.path == path]
        if rejected:
            for fault in rejected:
                whole.absorb(fault)
        else:
            fitting.append(faults)
    if not fitting:
        return [whole]
    every_form = fitting
    # The scheme that a block names tells which form was meant; a block that
    # names none may still be one of these forms.
    scheme = (*path, "scheme")
    fitting = [
        faults for faults in fitting
        if all(fault.path != scheme or fault.is_absent_field for fault in faults)
    ] or fitting

    def mismatch(faults):
        # Another form was meant when this one does not have the names that the
        # value uses, is told apart by a fixed value that differs, or needs more.
        inside = [fault for fault in faults if len(fault.path) <= len(path) + 1]
        fixed = sum(f.is_value and len(f.names) + len(f.choices) == 1 for f in inside)
        unknown = sum(fault.code == "field.unknown" for fault in inside)
        return unknown, fixed, sum(not fault.is_value for fault in inside)

    least = min(map(mismatch, fitting))
    alike = [faults for faults in fitting if mismatch(faults) == least]
    needed = {
        fault.path[-1]: None for faults in alike for fault in faults
        if fault.is_absent_field and fault.path[:-1] == path
    }
    chosen = min(alike, key=lambda faults: (len(faults), -sum(len(f.path) for f in faults)))
    # A field that one of these forms does without is not missing.
    for faults in alike:
        keys = {fault.key for fault in faults}
        chosen = [fault for fault in chosen if not fault.is_absent_field or fault.key in keys]
    if not chosen:
        return [_Fault(path, code="field.missing", needs=list(needed))]
    for fault in chosen:
        for faults in fitting:
            for other in faults:
                if other.key == fault.key:
                    fault.absorb(other)
        # The name itself is known when another form has it here.
        if (fault.names or fault.code == "field.unknown") and any(
            not any(_rejects(other, fault) for other in faults) for faults in every_form
        ):
            name = fault.path[-1] if fault.code else fault.instance
            fault.code = "scheme.incompatible"
            fault.detail = f"{_shown(name)} does not go with the rest of this block"
    return chosen


def _written_path(path: tuple, document: Any, matcher: _ReleaseMatcher) -> tuple:
    """Return the path in the document as written.

    A release read ``forcing_file`` as ``forcing.file``, for example, so a
    fault can sit at a path that the file does not have. The last step may
    be absent from the document: it is the name of a missing field.
    """
    aliases = matcher.control_aliases
    if aliases and path[:2] == ("model", "control") and path[2:]:
        control = document["model"]["control"]
        block = control.get("forcing")
        own_file = isinstance(block, Mapping) and "file" in block
        if path[2:4] == ("forcing", "file") and not own_file:
            path = (*path[:2], aliases["forcing"], *path[4:])
        elif path[2:3] == ("output",) and "output" not in control:
            rest = path[3:]
            if rest[:1] == ("dir",) and "dir" not in control[aliases["output"]]:
                rest = (aliases["dir"], *rest[1:])
            path = (*path[:2], aliases["output"], *rest)
    aliases = matcher.physics_aliases
    if aliases is not None and path[:2] == ("model", "physics") and path[3:]:
        selector, step = path[2:4]
        block = document["model"]["physics"].get(selector)
        family = folded_family(aliases.get(selector, selector), block)
        if family and step not in block:
            # {narp: {...}} was read as {scheme: narp, ...}.
            rest = () if step == "scheme" and step not in block[family] else path[3:]
            path = (*path[:3], family, *rest)
    return path


def path_text(path: tuple) -> str:
    """Write keys and list indexes as a path from the root of the document."""
    text = ""
    for step in path:
        text += f"[{step}]" if isinstance(step, int) else f".{step}" if text else str(step)
    # Reports are plain ASCII, whatever a misspelt name holds.
    return text.encode("ascii", "backslashreplace").decode("ascii")


def release_departures(document: Mapping, release: str) -> list[Departure]:
    """List every place where *document* departs from one frozen release."""
    matcher = _compiled_input_validator(_verified_inputs(release))
    content, errors = matcher.errors(document)
    departures = {}
    faults = _faults(errors)
    reported = {fault.path for fault in faults if not fault.is_absent_field} | {
        (*fault.path[:-1], _nearest_name(fault.path[-1], tuple(fault.known)))
        for fault in faults if fault.code == "field.unknown"
    }
    for fault in faults:
        if fault.is_absent_field and fault.path in reported:
            continue  # Its value or its misspelling is reported.
        code, detail = fault.render()
        path = _written_path(fault.path, content, matcher)
        if code == "scheme.unknown_name" and path[-1:] == ("value",):
            path = path[:-1]
        meant = _nearest_name(path[-1], tuple(fault.known)) if code == "field.unknown" else None
        departures[Departure(path_text(path), code, detail, path, meant)] = None
    return list(departures)


def closest_departures(
    document: Mapping, releases: Iterable[str]
) -> tuple[str, list[Departure], list[str]]:
    """Return the release *document* departs from least, and the departures.

    The newest release is taken when several are equally close; the others
    are returned last.
    """
    compared = {
        release: release_departures(document, release)
        for release in sorted(releases, key=_release_key, reverse=True)
    }
    release = min(compared, key=lambda tag: len(compared[tag]))
    least = len(compared[release])
    ties = [tag for tag in compared if tag != release and len(compared[tag]) == least]
    return release, compared[release], ties
