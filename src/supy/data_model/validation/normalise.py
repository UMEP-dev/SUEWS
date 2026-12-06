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
the stage cannot settle on its own. When every issue is collected, the checks
after it need not stop there: :func:`set_aside_spelling_clashes` makes a copy
that keeps the spelling the error tells the user to keep, so the later checks
can run on that copy and report their own findings.
"""

from __future__ import annotations

from collections.abc import Mapping
from dataclasses import dataclass, field
from pathlib import Path
from typing import Any

from ..core._yaml_io import safe_load_yaml
from ..core.field_renames import (
    _STEBBS_NESTED_KEYS,
    RAW_YAML_FIELD_RENAMES,
    STEBBS_PHYSICS_LEAF_RENAMES,
    _is_stebbs_refvalue_scalar,
    normalise_yaml_renames,
)
from ..core.physics_families import (
    PHYSICS_PUBLIC_KEY_ALIASES,
    STEBBS_PUBLIC_KEY_ALIASES,
    flatten_physics_in_config,
)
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
    """One option given under more than one spelling, and the spelling kept.

    Attributes
    ----------
    path : str
        Dotted YAML path of the mapping that holds the spellings (``"<root>"``
        for the top level).
    kept : str
        The spelling kept: the one the error tells the user to keep.
    set_aside : tuple of str
        The other spellings, left out of the copy the later checks read.
    message : str
        The error, in the words the model loader uses for the same clash.
    """

    path: str
    kept: str
    set_aside: tuple[str, ...]
    message: str


@dataclass(frozen=True)
class SpellingResolution:
    """A configuration with each spelling clash it could settle set aside.

    Attributes
    ----------
    data : Any
        A private copy of the input without the spellings set aside, or the
        input itself when there was nothing to set aside.
    clashes : tuple of SpellingClash
        Each clash settled, in the order found. A clash with no spelling to
        keep (two legacy spellings of one option, say) is left in ``data``
        and not listed, so the checks report it as they would anyway.
    """

    data: Any
    clashes: tuple[SpellingClash, ...] = ()

    def notice(self) -> str | None:
        """Say, in one sentence, that the later checks used the kept spellings."""
        if not self.clashes:
            return None
        kept = "; ".join(
            f"{_dotted(clash.path, clash.kept)} kept, "
            + ", ".join(f"'{name}'" for name in clash.set_aside)
            + " left out"
            for clash in self.clashes
        )
        return (
            "An option is given under more than one spelling, so the checks "
            "after that error read the configuration with the spelling the "
            f"error says to keep ({kept}). Their findings may change once the "
            "configuration gives each option once."
        )


def _dotted(path: str, key: str) -> str:
    return key if path == "<root>" else f"{path}.{key}"


def set_aside_spelling_clashes(raw_data: Any) -> SpellingResolution:
    """Copy *raw_data*, keeping one spelling of each option given under several.

    The model loader rejects a configuration that gives one option under two
    spellings and names the spelling to keep. This settles each such clash
    the way the error advises, so checks that come after the error can still
    run:

    - a deprecated spelling beside its current name, at any depth (the
      loader's rename map): the current name is kept;
    - a public physics spelling beside the internal one (``snow`` and
      ``snow_use``, in ``model.physics``) or a public STEBBS spelling beside
      the internal one (``parameter_source`` and ``parameters``, in a nested
      ``model.physics.stebbs``): the public spelling is kept;
    - a nested ``model.physics.stebbs`` beside flat STEBBS switches in
      ``model.physics``: the nested form is kept.

    Two legacy spellings of one option with no current spelling beside them
    have no spelling to keep, so they are left as given. The input is never
    modified.

    Parameters
    ----------
    raw_data : Any
        A configuration as loaded from YAML.

    Returns
    -------
    SpellingResolution
        The copy, and each clash settled.
    """
    if not isinstance(raw_data, Mapping):
        return SpellingResolution(data=raw_data)
    working = thaw_copy(raw_data)
    clashes: list[SpellingClash] = []
    _set_aside_renamed(working, "<root>", clashes)
    model = working.get("model")
    physics = model.get("physics") if isinstance(model, dict) else None
    if isinstance(physics, dict):
        _set_aside_public_aliases(
            physics,
            "model.physics",
            PHYSICS_PUBLIC_KEY_ALIASES,
            "ModelPhysics",
            clashes,
        )
        stebbs = physics.get("stebbs")
        if _is_nested_stebbs(stebbs):
            _set_aside_public_aliases(
                stebbs,
                "model.physics.stebbs",
                STEBBS_PUBLIC_KEY_ALIASES,
                "StebbsPhysics",
                clashes,
            )
            _set_aside_flat_stebbs(physics, clashes)
    if not clashes:
        return SpellingResolution(data=raw_data)
    return SpellingResolution(data=working, clashes=tuple(clashes))


def _is_nested_stebbs(entry: Any) -> bool:
    """Whether *entry* is a nested ``stebbs`` block (the loader's own test)."""
    return (
        isinstance(entry, dict)
        and not _is_stebbs_refvalue_scalar(entry)
        and any(key in entry for key in _STEBBS_NESTED_KEYS)
    )


def _set_aside_renamed(node: Any, path: str, clashes: list[SpellingClash]) -> None:
    """Drop deprecated spellings given beside their current name, at any depth."""
    if isinstance(node, list):
        for index, item in enumerate(node):
            _set_aside_renamed(item, f"{path}[{index}]", clashes)
        return
    if not isinstance(node, dict):
        return
    by_name: dict[str, list[str]] = {}
    for key in node:
        if isinstance(key, str):
            by_name.setdefault(RAW_YAML_FIELD_RENAMES.get(key, key), []).append(key)
    for name, keys in by_name.items():
        if len(keys) < 2 or name not in keys:
            continue
        for key in keys:
            if key == name:
                continue
            node.pop(key)
            clashes.append(
                SpellingClash(
                    path=path,
                    kept=name,
                    set_aside=(key,),
                    message=(
                        f"Both '{key}' (deprecated) and '{name}' are present at "
                        f"{path}. Use only '{name}'."
                    ),
                )
            )
    for key, value in node.items():
        child = key if path == "<root>" else f"{path}.{key}"
        _set_aside_renamed(value, child, clashes)


def _set_aside_public_aliases(
    node: dict,
    path: str,
    aliases: Mapping[str, str],
    class_name: str,
    clashes: list[SpellingClash],
) -> None:
    """Drop internal spellings given beside their public one."""
    for public, internal in aliases.items():
        if public not in node:
            continue
        others = [
            key
            for key in node
            if key != public and RAW_YAML_FIELD_RENAMES.get(key, key) == internal
        ]
        for key in others:
            node.pop(key)
            clashes.append(
                SpellingClash(
                    path=path,
                    kept=public,
                    set_aside=(key,),
                    message=(
                        f"{class_name}: both '{public}' and '{key}' are present. "
                        f"Use only '{public}'."
                    ),
                )
            )


def _set_aside_flat_stebbs(physics: dict, clashes: list[SpellingClash]) -> None:
    """Drop flat STEBBS switches given beside a nested ``stebbs`` block."""
    flat = sorted(
        key
        for key in physics
        if RAW_YAML_FIELD_RENAMES.get(key, key) in STEBBS_PHYSICS_LEAF_RENAMES
        or key in STEBBS_PHYSICS_LEAF_RENAMES
    )
    if not flat:
        return
    for key in flat:
        physics.pop(key)
    clashes.append(
        SpellingClash(
            path="model.physics",
            kept="stebbs",
            set_aside=tuple(flat),
            message=(
                "ModelPhysics: both nested 'stebbs' and flat STEBBS physics "
                f"switches ({', '.join(flat)}) are present. Use only the nested "
                "'stebbs' form."
            ),
        )
    )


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
