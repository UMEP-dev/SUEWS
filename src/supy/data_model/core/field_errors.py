"""Errors raised when a configuration field's own value or spelling is invalid."""

from __future__ import annotations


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
    """

    def __init__(
        self,
        message: str,
        *,
        path: str = "",
        kept: str | None = None,
        set_aside: tuple[str, ...] = (),
    ) -> None:
        super().__init__(message)
        self.path = path
        self.kept = kept
        self.set_aside = tuple(set_aside)

    def __reduce__(self):
        """Keep the attributes when the error is copied or pickled."""
        return (
            _rebuild_spelling_clash,
            (str(self), self.path, self.kept, self.set_aside),
        )


def _rebuild_spelling_clash(
    message: str, path: str, kept: str | None, set_aside: tuple[str, ...]
) -> SpellingClashError:
    """Rebuild a :class:`SpellingClashError` from its parts (for pickling)."""
    return SpellingClashError(message, path=path, kept=kept, set_aside=set_aside)
