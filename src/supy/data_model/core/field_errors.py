"""Errors raised when a configuration field or model rule check fails."""

from __future__ import annotations

from collections.abc import Sequence
from dataclasses import dataclass


@dataclass(frozen=True, slots=True)
class RuleFinding:
    """One discrete validator finding carried by :class:`StructuredRuleError`.

    ``rule_id`` names the rule that found the problem; ``code`` names the
    problem itself (a lowercase ``domain.problem`` code, gh#2870), so the same
    problem carries the same code whichever route reports it.
    """

    rule_id: str
    message: str
    code: str
    path: str | None = None
    site_index: int | None = None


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
            else separator.join(item.message for item in self.findings)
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


class ProfileKeyError(ValueError):
    """Invalid or colliding step key in a temporal profile mapping."""

    rule_id: str = "ten_minute_profile_keys"


class ProfileSlotValueError(ValueError):
    """Invalid or non-numeric slot value in a 10-minute temporal profile."""

    rule_id: str = "stebbs_ten_minute_profiles_complete"

    def __init__(self, message: str, *, slot: str | None = None) -> None:
        super().__init__(message)
        self.slot = slot
