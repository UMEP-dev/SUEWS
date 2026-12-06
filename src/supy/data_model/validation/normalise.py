"""The validator's single normalise stage.

Every validator path that inspects a raw configuration mapping (the
in-memory engine's structural and scientific checks, the staged scientific
check, phase C and the CLI dry-run) brings it to the current field spellings
through :func:`normalise_config`, so the steps live in one place and run in
one order.

The stage has two modes, because the checks need two different things:

- The structural check (``repair=True``) renames legacy spellings, records
  each rename for the report, and repairs legacy shapes (control
  sub-objects, STEBBS switches, profile keys, vertical-layer optical keys).
  Reporting and repairing those shapes is its job.
- Every other check (the default) renames legacy spellings and makes profile
  keys canonical, but repairs nothing: a malformed or ambiguous shape is left
  for the check to reject, and an ambiguous STEBBS form raises here, so that
  a check run on its own never passes input the structural check would have
  had to repair.

The stage does not upgrade a configuration across schema versions; that stays
with ``suews convert`` (``supy.util.converter.yaml_upgrade``).

An option given under two spellings at once (a *spelling clash*) is an error
the stage cannot settle on its own. The functions that own each fold of
spellings raise it as a ``SpellingClashError`` naming the path, the spelling
to keep (if any) and the spellings to set aside. The validator's entry
(:func:`prepare_validation_input`) runs those same folds once through
:func:`set_aside_spelling_clashes`, which makes a copy without the spellings
each error sets aside, so that every later check reads that copy and reports
its own findings, and the clash itself is reported once.
"""

from __future__ import annotations

from collections.abc import Mapping
from dataclasses import dataclass, field
from pathlib import Path
from typing import Any
import warnings

from ..core._yaml_io import safe_load_yaml
from ..core.field_errors import SpellingClashError
from ..core.field_renames import (
    ALL_FIELD_RENAMES,
    RAW_YAML_FIELD_RENAMES,
    fold_model_physics_spellings,
    normalise_yaml_renames,
    rename_keys_recursive,
)
from ..core.physics_families import flatten_physics_in_config
from ..core.profile import (
    normalise_hourly_profile_keys_in_raw_config,
    normalise_ten_minute_profile_keys_in_raw_config,
)
from .pipeline import phase_a
from .pipeline.document import thaw_copy


def read_config_text(path: str | Path) -> str:
    """Read a configuration file's text: the validator's one file read.

    Raises
    ------
    FileNotFoundError, OSError, UnicodeDecodeError
        As :meth:`pathlib.Path.read_text` does.
    """
    return Path(path).read_text(encoding="utf-8")


def parse_config_text(text: str) -> Any:
    """Parse configuration text: the validator's one YAML parse.

    Raises
    ------
    yaml.YAMLError, ValueError
        As :func:`supy.data_model.core._yaml_io.safe_load_yaml` does.
    """
    return safe_load_yaml(text)


@dataclass(frozen=True)
class NormalisedConfig:
    """A configuration mapping after the normalise stage.

    Attributes
    ----------
    data : Any
        A private copy of the input, with legacy spellings renamed, profile
        keys made canonical and readable physics names collapsed; with
        ``repair=True``, legacy shapes repaired too. Non-mapping input is
        returned as is.
    replacements : tuple of (str, str)
        With ``repair=True``: the ``(old, new)`` key renames, one entry per
        renamed occurrence in the order applied, followed by each legacy
        control or STEBBS fold not already listed. Profile-key changes and
        collapsed physics names are not recorded. Empty without ``repair``.
    """

    data: Any
    replacements: tuple[tuple[str, str], ...] = ()


def normalise_config(raw_data: Any, *, repair: bool = False) -> NormalisedConfig:
    """Bring a raw configuration mapping to the current spellings.

    Parameters
    ----------
    raw_data : Any
        A configuration as loaded from YAML. The input is never modified.
    repair : bool, default False
        Also repair legacy shapes and record the renames, as the structural
        check does. Other checks leave this off, so they see malformed input
        as given.

    Returns
    -------
    NormalisedConfig
        The normalised copy and, with ``repair``, the renames applied.

    Raises
    ------
    ValueError
        Without ``repair``: if ``model.physics`` gives STEBBS switches both
        nested and flat, or two flat spellings map to one switch (the model
        loader's own check, ``fold_stebbs_physics``).

    Notes
    -----
    With ``repair``, a configuration that selects observed soil moisture the
    legacy way keeps its legacy soil selectors: that YAML and its forcing
    must be converted together, so renaming the selector alone would hide the
    problem.
    """
    if not isinstance(raw_data, Mapping):
        return NormalisedConfig(data=raw_data)

    if not repair:
        working = normalise_yaml_renames(thaw_copy(raw_data))
        working, _ = normalise_hourly_profile_keys_in_raw_config(working)
        working, _ = normalise_ten_minute_profile_keys_in_raw_config(working)
        flatten_physics_in_config(working)
        return NormalisedConfig(data=working)

    from ..core.config import _uses_legacy_observed_soil  # ruff: ignore[import-outside-top-level]

    working = thaw_copy(raw_data)
    skip = phase_a.LEGACY_SOIL_SELECTORS if _uses_legacy_observed_soil(working) else ()
    replacements = phase_a.handle_renamed_parameters_in_parsed_yaml(working, skip=skip)
    working, compat_replacements = phase_a._normalise_phase_a_compatibility(working)
    seen = set(replacements)
    for replacement in compat_replacements:
        if replacement not in seen:
            replacements.append(replacement)
            seen.add(replacement)
    flatten_physics_in_config(working)
    return NormalisedConfig(data=working, replacements=tuple(replacements))


@dataclass(frozen=True)
class SpellingClash:
    """One option given under more than one spelling, and what was kept.

    Built from the :class:`~supy.data_model.core.field_errors.SpellingClashError`
    raised by the function that folds that option's spellings, so the
    decision about which spelling wins is that function's.

    Attributes
    ----------
    path : str
        Dotted YAML path of the mapping that holds the spellings (``""`` for
        the top level).
    kept : str or None
        The spelling kept, relative to *path*: the one the error tells the
        user to keep. ``None`` when the error names none of those given (two
        legacy spellings and no current one, say); then every spelling given
        is set aside.
    set_aside : tuple of str
        The spellings left out of the copy the later checks read, relative to
        *path*.
    message : str
        The error for the user.
    """

    path: str
    kept: str | None
    set_aside: tuple[str, ...]
    message: str

    def dotted(self, name: str) -> str:
        """Return the full YAML path of *name*, a spelling of this clash."""
        return f"{self.path}.{name}" if self.path else name


@dataclass(frozen=True)
class SpellingResolution:
    """A configuration with each spelling clash set aside.

    Attributes
    ----------
    data : Any
        A private copy of the input without the spellings set aside, or the
        input itself when there was nothing to set aside.
    clashes : tuple of SpellingClash
        Each clash set aside, one per option, in the order found.
    fault : str or None
        Why a clash could not be set aside, when the folds reported one the
        stage could not act on (a validator fault, not a configuration
        error). The clashes before it are still set aside.
    """

    data: Any
    clashes: tuple[SpellingClash, ...] = ()
    fault: str | None = None

    def notice(self) -> str | None:
        """Say, in one sentence, which spellings the later checks read."""
        if not self.clashes:
            return None
        parts = []
        for clash in self.clashes:
            left_out = ", ".join(f"'{name}'" for name in clash.set_aside)
            if clash.kept is None:
                parts.append(f"{left_out} at {clash.path or 'the top level'} left out")
            else:
                parts.append(f"{clash.dotted(clash.kept)} kept, {left_out} left out")
        return (
            "An option is given under more than one spelling, so the checks "
            "after that error read the configuration with the spelling the "
            "error says to keep, or with none of them where it names none "
            f"({'; '.join(parts)}). Their findings may change once the "
            "configuration gives each option once."
        )


def set_aside_spelling_clashes(raw_data: Any) -> SpellingResolution:
    """Copy *raw_data*, keeping one spelling of each option given under several.

    The functions that fold an option's spellings into one (the any-depth
    rename of deprecated names, and the ``model.physics`` folds the model
    loader runs) report a clash as a ``SpellingClashError`` naming the
    spelling to keep and the spellings to set aside. This runs them on the
    copy, removes the spellings each clash sets aside, and runs them again,
    until none reports a clash, so later checks can run on what is left:

    - when the error names a spelling to keep, the others are set aside;
    - when it names none (two legacy spellings of one option and no current
      one), every spelling given is set aside, since none can be chosen;
    - when two clashes concern one option (a deprecated, an internal and a
      public spelling, say), they are reported as one, naming every spelling
      and the one finally kept.

    The input is never modified. A clash the stage cannot act on (its
    spellings are not where the error says) stops the stage, and is
    returned as a ``fault`` rather than looping.

    Parameters
    ----------
    raw_data : Any
        A configuration as loaded from YAML.

    Returns
    -------
    SpellingResolution
        The copy, each clash set aside, and any fault.
    """
    if not isinstance(raw_data, Mapping):
        return SpellingResolution(data=raw_data)
    working = thaw_copy(raw_data)
    clashes: list[SpellingClash] = []
    fault: str | None = None
    # Each round removes at least one key, so the keys bound the rounds.
    for _ in range(_count_keys(working) + 1):
        error = _first_spelling_clash(working)
        if error is None:
            break
        clash = _clash_from_error(error)
        removed = _remove_spellings(working, clash)
        if not removed:
            fault = (
                f"A spelling clash at {clash.path or 'the top level'} could not "
                f"be set aside: {clash.message}"
            )
            break
        clashes.append(clash)
    else:  # pragma: no cover - every round removes a key
        fault = "Spelling clashes did not settle."
    if not clashes and fault is None:
        return SpellingResolution(data=raw_data)
    return SpellingResolution(
        data=working, clashes=_merge_chained(clashes), fault=fault
    )


def _count_keys(node: Any) -> int:
    if isinstance(node, Mapping):
        return len(node) + sum(_count_keys(value) for value in node.values())
    if isinstance(node, list):
        return sum(_count_keys(item) for item in node)
    return 0


def _first_spelling_clash(working: dict) -> SpellingClashError | None:
    """Run the spelling folds on copies of *working*; return the first clash.

    Paths in the error returned are made absolute.
    """
    try:
        rename_keys_recursive(working, RAW_YAML_FIELD_RENAMES)
    except SpellingClashError as error:
        return error
    model = working.get("model")
    physics = model.get("physics") if isinstance(model, Mapping) else None
    if not isinstance(physics, Mapping):
        return None
    try:
        with warnings.catch_warnings():
            warnings.simplefilter("ignore")
            fold_model_physics_spellings(thaw_copy(physics), "ModelPhysics")
    except SpellingClashError as error:
        return SpellingClashError(
            str(error),
            path=".".join(part for part in ("model.physics", error.path) if part),
            kept=error.kept,
            set_aside=error.set_aside,
        )
    except ValueError:
        # A shape the folds reject is not a spelling clash; the checks
        # report it as they would anyway.
        return None
    return None


def _clash_from_error(error: SpellingClashError) -> SpellingClash:
    set_aside = error.set_aside
    if error.kept is not None:
        set_aside = tuple(name for name in set_aside if name != error.kept)
    return SpellingClash(
        path=error.path, kept=error.kept, set_aside=set_aside, message=str(error)
    )


def _spellings_of(name: str) -> set[str]:
    """Every key that the folds read as *name*."""
    return {name} | {
        old
        for renames in (RAW_YAML_FIELD_RENAMES, ALL_FIELD_RENAMES)
        for old, new in renames.items()
        if new == name
    }


def _remove_spellings(working: dict, clash: SpellingClash) -> bool:
    """Remove each spelling *clash* sets aside from *working*.

    The folds name a spelling after any rename they applied first, so a key
    is matched by every spelling the folds read under that name. Returns
    whether every spelling was found and removed.
    """
    container: Any = working
    for part in [p for p in clash.path.split(".") if p]:
        if not isinstance(container, Mapping) or part not in container:
            return False
        container = container[part]
    found = True
    for name in clash.set_aside:
        *parents, leaf = name.split(".")
        node: Any = container
        for part in parents:
            matches = (
                [k for k in node if k in _spellings_of(part)]
                if isinstance(node, Mapping)
                else []
            )
            if len(matches) != 1:
                node = None
                break
            node = node[matches[0]]
        keys = (
            [k for k in node if k in _spellings_of(leaf)]
            if isinstance(node, Mapping)
            else []
        )
        if len(keys) != 1:
            found = False
            continue
        del node[keys[0]]
    return found


def _merge_chained(clashes: list[SpellingClash]) -> tuple[SpellingClash, ...]:
    """Report clashes over one option as one.

    A later clash at the same path that keeps the spelling an earlier clash
    kept, or sets that spelling aside, is about the same option: one error
    names every spelling given and the one finally kept.
    """
    merged: list[SpellingClash] = []
    for clash in clashes:
        earlier = next(
            (
                index
                for index, previous in enumerate(merged)
                if previous.path == clash.path
                and previous.kept is not None
                and (
                    previous.kept == clash.kept
                    or previous.kept in clash.set_aside
                )
            ),
            None,
        )
        if earlier is None:
            merged.append(clash)
            continue
        previous = merged[earlier]
        set_aside = tuple(dict.fromkeys((*previous.set_aside, *clash.set_aside)))
        given = ", ".join(f"'{name}'" for name in (*set_aside, clash.kept) if name)
        advice = f"Use only '{clash.kept}'." if clash.kept else "Use only one spelling."
        merged[earlier] = SpellingClash(
            path=clash.path,
            kept=clash.kept,
            set_aside=set_aside,
            message=(
                f"One option is given under several spellings ({given}) at "
                f"{clash.path or 'the top level'}. {advice}"
            ),
        )
    return tuple(merged)


@dataclass(frozen=True)
class PreparedInput:
    """A configuration read and normalised once, with the views the checks read.

    :func:`prepare_validation_input` builds it at the validator's entry, so
    that every check reads one result instead of reading or normalising the
    configuration again (gh#2671). The views are shared: a check that changes
    one works on its own copy.

    Attributes
    ----------
    raw : Any
        The configuration as given (a private copy).
    text : str or None
        The text it was parsed from, when it came from a file.
    path : Path or None
        The file it came from.
    spelling : SpellingResolution
        Each spelling clash set aside; ``spelling.data`` is ``raw`` without
        the spellings set aside, otherwise as written.
    structural : NormalisedConfig or None
        ``spelling.data`` normalised with ``repair=True``, as the structural
        check reads it; ``None`` when normalising failed.
    plain : Any
        ``spelling.data`` normalised without repair, as the later checks read
        it; ``None`` when normalising failed.
    structural_error, plain_error : str or None
        Why the view could not be built.
    """

    raw: Any
    text: str | None = None
    path: Path | None = None
    spelling: SpellingResolution = field(
        default_factory=lambda: SpellingResolution(data=None)
    )
    structural: NormalisedConfig | None = None
    structural_error: str | None = None
    plain: Any = None
    plain_error: str | None = None

    @property
    def data(self) -> Any:
        """The configuration as written, without the spellings set aside."""
        return self.spelling.data


def prepare_validation_input(
    raw: Any, *, text: str | None = None, path: str | Path | None = None
) -> PreparedInput:
    """Normalise *raw* once and build every view the checks read.

    Parameters
    ----------
    raw : Any
        The configuration as loaded (never modified).
    text : str, optional
        The text *raw* was parsed from.
    path : str or Path, optional
        The file *raw* came from.

    Returns
    -------
    PreparedInput
        The configuration with spelling clashes set aside, and its structural
        and plain views (or why each could not be built).
    """
    raw_copy = thaw_copy(raw)
    spelling = set_aside_spelling_clashes(raw_copy)
    structural: NormalisedConfig | None = None
    structural_error: str | None = None
    plain: Any = None
    plain_error: str | None = None
    if isinstance(spelling.data, Mapping):
        try:
            structural = normalise_config(spelling.data, repair=True)
        except ValueError as exc:
            structural_error = str(exc)
        try:
            plain = normalise_config(spelling.data).data
        except ValueError as exc:
            plain_error = str(exc)
    else:
        plain = spelling.data
    return PreparedInput(
        raw=raw_copy,
        text=text,
        path=Path(path) if path is not None else None,
        spelling=spelling,
        structural=structural,
        structural_error=structural_error,
        plain=plain,
        plain_error=plain_error,
    )


def read_validation_input(path: str | Path) -> PreparedInput:
    """Read the configuration file at *path* and prepare it, in one step.

    Raises
    ------
    FileNotFoundError, OSError, UnicodeDecodeError, yaml.YAMLError, ValueError
        When the file cannot be read or parsed.
    """
    resolved = Path(path).resolve()
    text = read_config_text(resolved)
    return prepare_validation_input(parse_config_text(text), text=text, path=resolved)
