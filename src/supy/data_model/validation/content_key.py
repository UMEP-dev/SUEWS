"""Tell whether a configuration still has the content it had before.

:func:`content_key` gives the same key for the same content only, so that what has been
worked out from a configuration can be used again as long as nothing in it has changed.
"""

from __future__ import annotations

from dataclasses import is_dataclass
from datetime import date, time, timedelta
from enum import Enum
from hashlib import sha256
import pickle
from types import BuiltinFunctionType, FunctionType, MappingProxyType, SimpleNamespace
from typing import Any

import numpy as np
from pydantic import BaseModel

from ..core.type import _SchemeActiveGuard, _WeakConfigRef

__all__ = ["content_key"]

#: What pickle writes with all that it holds. The two at the end stand in a model for
#: the configuration that it is part of, and are not needed to read a value.
_WRITTEN_WHOLE = (
    BaseModel,
    Enum,
    date,
    time,
    timedelta,
    np.generic,
    np.ndarray,
    FunctionType,
    BuiltinFunctionType,
    _SchemeActiveGuard,
    _WeakConfigRef,
)


class _Writer(pickle.Pickler):
    """Write the content of a value, never to be read back."""

    def reducer_override(self, value: Any) -> Any:
        """Return how to write a *value* that is no plain number, text or container."""
        if isinstance(value, type):
            if value.__module__ == "builtins":
                return NotImplemented
            # Classes made for one type, ``RefValue[str]``, cannot be found by name.
            return str, (f"{value.__module__}.{value.__qualname__} {id(value)}",)
        if isinstance(value, MappingProxyType):
            return dict, (dict(value),)
        if isinstance(value, _WRITTEN_WHOLE) or is_dataclass(value):
            return NotImplemented
        # It may keep some of its content where pickle does not look.
        raise TypeError(f"The content of a {type(value).__name__} is not known.")


def content_key(*values: Any) -> bytes | None:
    """Return a key for the content of *values*, None where it cannot be told.

    Values with the same key have the same content, also the values that a model holds
    beside its fields and which of them were given. The other way round this is not
    promised: the same content can have two keys.
    """
    key = sha256()
    try:
        _Writer(SimpleNamespace(write=key.update), protocol=5).dump(values)
    except Exception:  # Whatever stands in there, the caller can do without a key.
        return None
    return key.digest()
