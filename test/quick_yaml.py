"""Read YAML in the tests with libyaml, which is several times faster."""

from __future__ import annotations

from typing import IO, Any

import yaml

# Like ``yaml.safe_load``, but with the C scanner and parser where PyYAML has them.
_LOADER = getattr(yaml, "CSafeLoader", yaml.SafeLoader)


def read_yaml(source: str | IO[str]) -> Any:
    """Return what ``yaml.safe_load`` gives for a configuration in a test.

    Not for a test about the reading itself: the two word some errors differently.
    """
    return yaml.load(source, Loader=_LOADER)
