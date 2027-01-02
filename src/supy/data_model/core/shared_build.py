"""Build a configuration once per document within one validation check.

One check of a configuration asks the loader for a ``SUEWSConfig`` at
several points: the search for missing values reads the defaults that the
model fills in, engine-contract planning needs to know which paths the model
refuses, the consistency check turns model errors into findings, runtime
readiness runs ``validate_for_engine`` on the model, and, when earlier checks
failed, the engine contract is evaluated alongside those errors. When the
document has not changed between those points (no science fix was applied,
no spelling clash was set aside), they hand the loader the same input, and
the loader builds the same model each time (gh#2867). A check that reads a
YAML file gives the consistency check its own input (it carries the file
path), so that request is built separately.

Inside :func:`one_build_per_document`, ``SUEWSConfig._validate_raw_mapping``
remembers each model it builds, keyed by the content of its whole input
(the bookkeeping keys included), and answers a later request with the same
input from memory. A refusal is remembered as well: each later request raises
the same ``ValidationError``, so every caller reports the same errors. Callers
read the error and never change it. Any other exception is not remembered.
Outside the scope nothing is remembered.

The model is shared by the callers that asked for it, so they must treat it
as read-only: no stage may change its fields. Stages only add private
bookkeeping that no later stage's verdict reads: the engine-contract findings
that ``readiness._check_config_engine_contract`` sets afresh around each use,
and entries in the model's validation summary. Because the fields are
unchanged since the loader built the model, that function exempts it from
the exit gate's rebuild (``exit_gate.just_built``), both for runtime
readiness and for the engine contract evaluated alongside errors; a stage
that changed a field would break both assumptions.
"""

from collections.abc import Iterator
from contextlib import contextmanager
from contextvars import ContextVar
from typing import Any

from . import exit_gate

_BUILDS: ContextVar[dict[str, tuple[Any, dict[str, Any]]] | None] = ContextVar(
    "supy_shared_builds", default=None
)

# The loader replaces these entries of its input with the validated
# sub-models; a remembered build replays the same replacement.
_REPLACED_KEYS = ("model", "sites")


@contextmanager
def one_build_per_document() -> Iterator[None]:
    """Share loader builds of identical input until the scope ends.

    A nested scope uses the outer one, so one check keeps one memory.
    """
    if _BUILDS.get() is not None:
        yield
        return
    token = _BUILDS.set({})
    try:
        yield
    finally:
        _BUILDS.reset(token)


def recall(config_data: dict) -> tuple[str | None, Any]:
    """Return ``(key, outcome)`` for *config_data*.

    ``outcome`` is the model, the ``ValidationError`` where the loader refused
    the input, or ``None`` if it was not built yet.

    The key is ``None`` outside the scope, during an exit-gate re-validation,
    or when the input holds values that cannot be spelled by content
    (:func:`exit_gate.fingerprint`); such input is always built afresh.
    """
    builds = _BUILDS.get()
    if builds is None or exit_gate.REVALIDATING.get():
        return None, None
    key = exit_gate.fingerprint(config_data)
    if key is None:
        return None, None
    entry = builds.get(key)
    if entry is None:
        return key, None
    outcome, replaced = entry
    for name, value in replaced.items():
        config_data[name] = list(value) if isinstance(value, list) else value
    return key, outcome


def remember(key: str | None, config_data: dict, outcome: Any) -> None:
    """Remember *outcome*, a model or a refusal, of the input spelled *key*."""
    builds = _BUILDS.get()
    if key is None or builds is None:
        return
    replaced = {
        name: list(value) if isinstance(value, list) else value
        for name in _REPLACED_KEYS
        if name in config_data
        for value in (config_data[name],)
    }
    builds[key] = (outcome, replaced)
