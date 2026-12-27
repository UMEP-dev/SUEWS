"""Prepare one model-step forcing frame for the checks of a document.

File validation still reads the original observations separately. The date
and coverage checks use the index of the prepared frame. Run readiness uses
the frame itself. All three must treat it as read-only.
"""

from collections.abc import Callable, Generator
from contextlib import contextmanager
from contextvars import ContextVar
from functools import lru_cache
from pathlib import Path

import pandas as pd

type _Source = Path | tuple[Path, ...]
type _Reader = Callable[[_Source, int | None], pd.DataFrame]


def _read(source: _Source, tstep: int | None) -> pd.DataFrame:
    from ....suews_sim import SUEWSSimulation  # ruff: ignore[import-outside-top-level]

    if isinstance(source, tuple):
        return SUEWSSimulation._load_forcing_from_list(list(source), tstep_mod=tstep)
    return SUEWSSimulation._load_forcing_file(source, tstep_mod=tstep)


_reader = ContextVar[_Reader]("supy_forcing_reader", default=_read)


@contextmanager
def share_prepared_forcing() -> Generator[None]:
    """Keep the last successful read for this check only, never across calls."""
    read = lru_cache(maxsize=1)(_read)
    token = _reader.set(read)
    try:
        yield
    finally:
        _reader.reset(token)
        read.cache_clear()


def prepared_forcing(
    files: str | Path | list[str | Path], yaml_dir: Path, tstep: int | None
) -> pd.DataFrame:
    """Resolve relative paths as in the YAML file, preserving list order."""

    def resolve(item: str | Path) -> Path:
        path = Path(item).expanduser()
        return path if path.is_absolute() else yaml_dir / path

    source = tuple(map(resolve, files)) if isinstance(files, list) else resolve(files)
    return _reader.get()(source, tstep)
