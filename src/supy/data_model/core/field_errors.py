"""Errors raised when a configuration field or model rule check fails."""

from __future__ import annotations

from collections.abc import Mapping, Sequence
from dataclasses import dataclass
from typing import Any

_LIMIT_ERRORS = frozenset({
    "greater_than",
    "greater_than_equal",
    "less_than",
    "less_than_equal",
})


def pydantic_message(error: Mapping[str, Any]) -> str:
    """Return the text of one pydantic *error*, with the value beside a limit.

    Pydantic names only the limit that a number breaks.
    """
    message = error["msg"]
    if error.get("type") in _LIMIT_ERRORS:
        given = error["input"]
        if isinstance(given, Mapping):
            given = given.get("value", given)
        message += f", got {getattr(given, 'value', given)}"
    return message


@dataclass(frozen=True, slots=True)
class RuleFinding:
    """One discrete validator finding carried by :class:`StructuredRuleError`.

    ``rule_id`` names the rule that found the problem; ``code`` names the
    problem itself (a lowercase ``domain.problem`` code, gh#2870), matching the
    catalogue route's problem vocabulary where shared.
    """

    rule_id: str
    message: str
    code: str
    path: str | None = None
    site_index: int | None = None
    fix: str | None = None


class StructuredRuleError(ValueError):
    """A ``ValueError`` carrying discrete :class:`RuleFinding` entries.

    Direct callers of ``SUEWSConfig`` still catch ``ValueError`` and see the
    rendered message text; validation routes unpack ``findings`` directly
    instead of splitting exception text into findings.
    """

    def __init__(
        self,
        findings: Sequence[RuleFinding],
        message: str | None = None,
        *,
        separator: str = "; ",
    ) -> None:
        self.findings: tuple[RuleFinding, ...] = tuple(findings)
        if not self.findings:
            raise ValueError("StructuredRuleError requires at least one finding")
        rendered = (
            message
            if message is not None
            else separator.join(dict.fromkeys(item.message for item in self.findings))
        )
        super().__init__(rendered)


class InvalidFieldValue(ValueError):
    """A field's own value is invalid, whatever the rest of the configuration says.

    Raised where a value is read and resolved (for example a physics scheme
    given by a name that matches no scheme). A ``ValueError`` subclass, so
    model validators report it as before; the validator's rule runner reads
    ``path`` to record a rule that depends on the field as skipped because
    of it, rather than as a validator fault.

    Attributes
    ----------
    path : str
        Dotted YAML path of the invalid field, for example
        ``model.physics.net_radiation``.
    code : str
        The problem with the value (gh#2870): ``scheme.unknown_name`` for a
        physics option that names no scheme, otherwise a shared ``field.*`` or
        ``value.*`` code.
    """

    rule_id: str = "invalid_field_value"

    def __init__(self, path: str, message: str, *, code: str) -> None:
        super().__init__(message)
        self.path = path
        self.code = code


class NullValueError(ValueError):
    """A null on a field that does not accept one.

    ``path`` names the field as the check wrote it, so a route that reports
    the error can name the problem by the field's read condition (gh#2870).
    """

    def __init__(self, path: str, message: str) -> None:
        super().__init__(message)
        self.path = path


class WrongTypeError(ValueError):
    """A field's own check refused a value of a type the field does not take.

    Raised in place of a plain ``ValueError`` (for example a boolean written
    into a numeric field), so the model check names the problem
    ``value.wrong_type`` (gh#2870) while callers that catch ``ValueError``
    and the message they see are unchanged.
    """

    code: str = "value.wrong_type"


class ProfileKeyError(ValueError):
    """Invalid or colliding step key in a temporal profile mapping.

    ``code`` names the problem (gh#2870); ``rule_id`` names the rule that
    owns the keys of a 10-minute profile.
    """

    rule_id: str | None = "ten_minute_profile_keys"
    code: str = "profile.bad_keys"


class HourlyProfileKeyError(ProfileKeyError):
    """Invalid or colliding hour key in a 24-hour profile mapping.

    It names the same problem as :class:`ProfileKeyError` but no rule: the
    route that finds it reports it under its own rule.
    """

    rule_id: str | None = None


class ProfileSlotValueError(ValueError):
    """Invalid or non-numeric slot value in a 10-minute temporal profile."""

    rule_id: str = "stebbs_ten_minute_profiles_complete"

    def __init__(self, message: str, *, slot: str | None = None) -> None:
        super().__init__(message)
        self.slot = slot
