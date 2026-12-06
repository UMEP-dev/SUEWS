"""Errors raised when a configuration field's own value or spelling is invalid."""

from __future__ import annotations

from collections.abc import Iterable
from dataclasses import dataclass

#: One step of a path into a YAML document: a mapping key or a list index.
PathPart = str | int
#: A path into a YAML document, outermost step first.
KeyPath = tuple[PathPart, ...]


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
    """

    def __init__(self, path: str, message: str) -> None:
        super().__init__(message)
        self.path = path


class SpellingClashError(ValueError):
    """One option is given under more than one spelling.

    Raised by the function that folds the spellings of an option into one,
    where it finds two of them in the same mapping. A ``ValueError``
    subclass with the message unchanged, so model validators report it as
    before; validation code reads the attributes, never the message, to set
    the clash aside and keep checking.

    Attributes
    ----------
    path : str
        Dotted path of the mapping that holds the spellings, relative to the
        mapping the raising function was given (``""`` for that mapping).
    kept : str or None
        The spelling the message tells the user to keep, relative to *path*,
        or ``None`` when the message names none of those given (for example
        two legacy spellings and no current one).
    set_aside : tuple of str
        The other spellings given, relative to *path*.
    clash : SpellingClash or None
        The same clash as a record, where the raising function settled it
        from one (``model.physics``); ``None`` otherwise.
    """

    def __init__(
        self,
        message: str,
        *,
        path: str = "",
        kept: str | None = None,
        set_aside: tuple[str, ...] = (),
        clash: SpellingClash | None = None,
    ) -> None:
        super().__init__(message)
        self.path = path
        self.kept = kept
        self.set_aside = tuple(set_aside)
        self.clash = clash


@dataclass(frozen=True)
class SpellingClash:
    """One option given under more than one spelling, as data.

    Settled by the rank of each spelling, never by the order of the keys:
    the spelling of the highest rank is kept where it is the only one of
    that rank; otherwise none is (for example two deprecated spellings).

    Attributes
    ----------
    option : tuple
        Identity of the option: its path in current internal names, as key
        and index steps. Every spelling of one option shares it.
    kept : tuple or None
        Path of the spelling kept, as the input holds it, or ``None``.
    set_aside : tuple of tuple
        Paths of the other spellings given, as the input holds them.

    Paths are relative to the mapping that was inspected.
    """

    option: KeyPath
    kept: KeyPath | None
    set_aside: tuple[KeyPath, ...]

    def rebased(self, prefix: KeyPath) -> SpellingClash:
        """Return this clash with every path below *prefix*."""
        return SpellingClash(
            option=prefix + self.option,
            kept=None if self.kept is None else prefix + self.kept,
            set_aside=tuple(prefix + path for path in self.set_aside),
        )


def clash_by_rank(
    option: KeyPath, spellings: Iterable[tuple[KeyPath, int]], *, min_kept_rank: int = 1
) -> SpellingClash | None:
    """Settle the spellings of one option by rank, or ``None`` if one is given.

    The spelling of the highest rank is kept when it is the only one of that
    rank and its rank is at least *min_kept_rank*; every other spelling is
    set aside.
    """
    given = list(spellings)
    if len(given) < 2:
        return None
    top = max(rank for _, rank in given)
    at_top = [path for path, rank in given if rank == top]
    kept = at_top[0] if len(at_top) == 1 and top >= min_kept_rank else None
    return SpellingClash(
        option=option,
        kept=kept,
        set_aside=tuple(path for path, _ in given if path != kept),
    )
