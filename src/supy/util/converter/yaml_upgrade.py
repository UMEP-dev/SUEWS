"""YAML-to-YAML schema upgrade tool for supy configurations.

Provides a supported upgrade path between formal supy releases. When the
validator on master tightens a structural rule (internal-only fields, union
dispatch, renamed sections), add a handler here keyed by
`(from_schema_version, to_schema_version)` so existing user YAMLs keep working.

See gh#1301, gh#1304.
"""

from __future__ import annotations

import calendar
from collections.abc import Iterable, Iterator, Mapping, Sequence
from contextlib import contextmanager, suppress
from contextvars import ContextVar
from dataclasses import dataclass, field
from functools import cache, wraps
from itertools import pairwise
import math
import numbers
import os
from pathlib import Path
import sys
from typing import Callable, Optional, Union
import unicodedata
import warnings

from packaging.version import InvalidVersion as _InvalidVersion, Version as _PkgVersion
import yaml

from ...constants import C2K
from ...data_model.configuration import CURRENT_SCHEMA_VERSION
from ...data_model.configuration.departures import Departure, closest_departures
from ...data_model.configuration.frozen_schema import (
    FrozenSchemaError,
    _is_unquoted_number,
    _schema_label_value,
    candidate_releases,
    matching_releases,
    matching_writer_labels,
    release_file_labels,
)
from ...data_model.configuration.migration import (
    SchemaMigrator,
    _unquoted_label_hint,
)
from ...data_model.configuration.version import SCHEMA_VERSIONS
from ...data_model.core import field_names as ledger
from ...data_model.core._entry import (
    SIGNATURE_KEYS,
    check_entry_label,
    scan_entry_clashes,
    signature_text,
)
from ...data_model.core._yaml_io import (
    _MAX_DEPTH,
    MAX_REPEATED_ENTRIES,
    DuplicateKeyError,
    GraphError,
    check_renderable_int_values,
    detached_copy,
    load_user_yaml,
)
from ...data_model.core.field_names import (
    SpellingClashError,
)
from ...data_model.core.physics_families import STEBBS_PUBLIC_KEY_ALIASES, coerce_nested_to_flat
from ...data_model.core.physics_written import (
    refuse_boolean_methods,
    reserved_option_codes,
    respell_options,
    surplus_option_refs,
)
from ...data_model.core.surface import (
    collect_and_clear_vertical_layer_optical_nulls_in_raw_config,
    strip_vertical_layer_cross_facet_keys_in_raw_config,
)
from ...data_model.core.profile import (
    TEN_MINUTE_PROFILE_ALIAS_GROUPS as _TEN_MINUTE_PROFILE_ALIAS_GROUPS,
    normalise_ten_minute_profile_key,
    normalise_ten_minute_profile_mapping,
)
from ...data_model.core.state import HDD_ID, validate_sdd_id
from ...data_model.validation.required_fields import (
    LAND_COVER_SURFACES,
    NON_WATER_SURFACES,
    WATER_DISTRIBUTION_REQUIRED,
)
from .._forcing import SOIL_CONVERT_HINT

# ---------------------------------------------------------------------------
# Package-version -> schema-version resolver
#
# The user typically knows the supy release tag (e.g. "2026.4.3") not the
# internal schema version. This table maps release tags to the schema version
# they shipped with. Extend when a release bumps `CURRENT_SCHEMA_VERSION`.
# ---------------------------------------------------------------------------

# Retrospectively-assigned schema versions per formal release tag. The
# `SCHEMA_VERSIONS` lineage in `src/supy/data_model/configuration/version.py`
# anchors each value here — see that file's docstring for the history of
# why the schema version was frozen at "2025.12" through several structural
# changes (gh#1304) and how the retrospective audit settled on these
# labels.
#
# * `2025.10` covers the 2025.10.15 shape and `2025.11` the 2025.11.20
#   shape (both pre-#879 STEBBS layout). 2025.11.20 added fields and
#   removed none, and its other changes (an enum split, tighter bounds,
#   new defaults) leave the layout alone, so every `2025.11` route also
#   serves `2025.10` (gh#2733 gave each release its own label). One
#   meaning differs: a 2025.10 `Wall*` construction property (`Wallx1`,
#   `WallThickness`, `WallDensity` and the rest) describes walls and
#   roof together; the 2025.10 routes copy `Wallx1` to both wall and
#   roof (`Roofx1` -> `RoofOuterCapFrac`, gh#2742), while the remaining
#   `Wall*` construction properties carry to the walls only (and the two
#   initial surface temperatures are dropped as runtime state).
# * `2026.1` covers the 2026.1.28 shape (post-#879 STEBBS clean-up; still
#   pre-#1261 setpoint split, still carries DeepSoilTemperature and the
#   DHW volume bounds).
# * `2026.4` is the current schema (post-#1240 / #1242 / #1261).
# Literal kept as a fallback (and regression anchor; `2025.10` is a
# retrospective label, not what 2025.10.15 carried) in case the
# shipped registry is unavailable for any reason. The live mapping below is
# DERIVED from src/supy/_model_registry/registry.yaml so the lineage has a
# single source of truth; this fallback must stay equal to the derived map.
_PACKAGE_TO_SCHEMA_FALLBACK: dict[str, str] = {
    "2025.10.15": "2025.10",
    "2025.11.20": "2025.11",
    "2026.1.28": "2026.1",
    "2026.4.3": "2026.4",
    "2026.6.5": "2026.5",
}


def _build_package_to_schema() -> dict[str, str]:
    """Derive the release-tag -> schema map from the shipped registry.

    Falls back to the retrospective literal if the registry cannot be imported
    (e.g. a partial install), so the upgrader never loses this mapping.
    """
    try:
        from supy._model_registry import list_model_versions

        # Build inside the try: registry.yaml is read lazily on the first call
        # to list_model_versions(), so a missing/malformed registry raises here
        # (not at import) and must also degrade to the literal fallback.
        return {
            v.tag: v.schema_version
            for v in list_model_versions()
            if v.schema_version is not None
        }
    except Exception:
        return dict(_PACKAGE_TO_SCHEMA_FALLBACK)


_PACKAGE_TO_SCHEMA: dict[str, str] = _build_package_to_schema()
_COLLAPSED_DEV_LABELS = frozenset(f"2026.5.dev{i}" for i in range(1, 15))


def _resolve_package_to_schema(version: str) -> str:
    """Map a release tag like '2026.4.3' to its schema version.

    If the supplied string is already a known schema version, it is returned
    unchanged. Unknown strings are returned as-is so downstream dispatch can
    surface a clear 'no migration path' error rather than silently remapping.
    """
    if version in _PACKAGE_TO_SCHEMA:
        return _PACKAGE_TO_SCHEMA[version]
    # A reused label cannot be resolved without the document's content.
    if version == "0.1":
        raise YamlUpgradeError(
            "Label '0.1' requires content-based resolution; candidates are "
            f"{', '.join(_LABEL_0_1_RELEASES)}. Specify -f <release tag>."
        )
    # The collapsed development cycle retains its released migration route.
    if version in _COLLAPSED_DEV_LABELS:
        return "2026.5"
    return version


def _migration_endpoint(version: str, migrator: SchemaMigrator | None = None) -> str:
    """Resolve a route endpoint before accepting even an identity migration.

    The legacy 0.1 target is registered on SchemaMigrator. As a source
    writer label it still needs content resolution before reaching here.
    """
    if isinstance(version, str):
        lineage = "0.1" if version == "0.1" else _resolve_package_to_schema(version)
        routes = _HANDLERS if migrator is None else migrator.migration_handlers
        if (
            lineage in {"0.0", CURRENT_SCHEMA_VERSION}
            or lineage in SCHEMA_VERSIONS
            or lineage in _PACKAGE_TO_SCHEMA.values()
            or any(lineage in edge for edge in routes)
        ):
            return lineage
    raise _UnknownMigrationVersion(f"No migration path available for unknown schema {version!r}")


def _schema_sort_key(label: str):
    """Order schema labels as versions; an unparsable label sorts first."""
    try:
        return (1, _PkgVersion(label))
    except _InvalidVersion:
        return (0, _PkgVersion("0"))


# The releases that wrote ``schema_version: 0.1`` into a saved file.
_LABEL_0_1_RELEASES = ("2025.10.15", "2025.11.20")


def _signature_agrees(signature: str, source_schema: str) -> bool:
    """Say whether a file's label is consistent with the schema of ``--from``.

    Reused labels agree with any release that wrote them.
    """
    try:
        writers = candidate_releases(signature)
    except FrozenSchemaError as exc:
        raise YamlUpgradeError(f"Cannot verify configuration signature: {exc}") from exc
    if writers:
        return source_schema in writers.values()
    return _resolve_package_to_schema(signature) == source_schema


# ---------------------------------------------------------------------------
# Logging helper (used by handlers; defined before handler module-level
# constants so any import-time wiring stays self-contained).
# ---------------------------------------------------------------------------


# An in-memory conversion (``to_current_schema``) collects the converter's
# messages here instead of printing them; a context variable keeps
# concurrent loads in other threads or tasks apart.
_LOG_SINK: ContextVar[tuple[list[str], bool] | None] = ContextVar(
    "_yaml_upgrade_log_sink", default=None
)


@contextmanager
def capture_upgrade_log(*, warnings_only: bool = False):
    """Capture one conversion and restore the outer sink even on failure."""
    messages: list[str] = []
    token = _LOG_SINK.set((messages, warnings_only))
    try:
        yield messages
    finally:
        _LOG_SINK.reset(token)


def _advise(message: str) -> None:
    """Keep advisories even when the caller suppresses progress messages."""
    sink = _LOG_SINK.get()
    if sink is None:
        _log(message)
    else:
        messages, _ = sink
        messages.append(message)


def _log(message: str) -> None:
    sink = _LOG_SINK.get()
    if sink is not None:
        messages, warnings_only = sink
        if not warnings_only or message.lower().startswith("warning:"):
            messages.append(message)
        return
    # Dereference sys.stderr at call time so pytest capsys / CliRunner can
    # intercept. Binding it in the signature would cache the original
    # stream and bypass capture fixtures.
    print(message, file=sys.stderr)


# ---------------------------------------------------------------------------
# Generic handler utilities
# ---------------------------------------------------------------------------

Handler = Callable[[dict], dict]


def _walk_site_container(cfg: dict, name: str) -> Iterable[dict]:
    """Yield each `sites[*].properties.<name>` mapping in `cfg`.

    Defensively skips sites or properties that are missing or non-dict so
    handlers can iterate without re-implementing the same guards. STEBBS
    parameters split across `building_archetype` (wall/roof, setpoints) and
    `stebbs` (DHW volumes, soil temperature, emissivity), so migration
    deltas are expressed per container.
    """
    for site in cfg.get("sites", []) or []:
        if not isinstance(site, dict):
            continue
        props = site.get("properties")
        if not isinstance(props, dict):
            continue
        container = props.get(name)
        if isinstance(container, dict):
            yield container


def _rename_field(
    arch: dict, old_name: str, new_name: str, cls: str, where: str
) -> bool:
    """Apply one ledger rename through :func:`ledger.rename_key` and log it.

    A rename never overwrites or drops a value: a mapping holding another
    spelling of the field raises :class:`YamlSpellingClashError`.
    """
    try:
        renamed = ledger.rename_key(arch, cls, old_name, new_name, where)
    except ledger.SpellingClashError as clash:
        raise YamlSpellingClashError(clash.location, clash.clashes) from None
    if renamed:
        _log(f"[yaml-upgrade]   renamed {old_name!r} -> {new_name!r}")
    return renamed


def _refuse_node_clashes(node: dict, owner: str, where: str) -> None:
    """Refuse when *node*, a mapping of *owner*, spells one field twice.

    For handler code that moves a field across mappings (a fold, a block
    lifted to a new key): it checks before moving, so a move never meets a
    value already in place and never chooses between two values.
    """
    clashes = ledger.node_clashes(node, owner, where)
    if clashes:
        raise YamlSpellingClashError(where, clashes)


def _drop_obsolete_field(
    arch: dict, name: str, reason: str, cls: str, where: str
) -> bool:
    """Drop `name` from `arch`, a mapping of model class `cls`, and log why.

    Use when the current schema no longer carries the field at all. Logging
    is the contract: the alternative (Pydantic `extra="ignore"`) silently
    swallows user data without trace, which is exactly the bug this helper
    exists to make impossible. The drop goes through
    :func:`ledger.drop_key`, so a mapping that also spells the field another
    way raises :class:`YamlSpellingClashError` instead of losing both values.
    """
    try:
        dropped = ledger.drop_key(arch, cls, name, where)
    except ledger.SpellingClashError as clash:
        raise YamlSpellingClashError(clash.location, clash.clashes) from None
    if dropped:
        _log(f"[yaml-upgrade]   dropped {name!r} ({reason})")
    return dropped


# Model classes whose renames and drops each handler applies, at every place
# the model tree holds them (``ledger.containers``). The renames and retire
# reasons come from the field-name ledger (#2690).
_ARCH = frozenset({"ArchetypeProperties"})
_STEBBS = frozenset({"StebbsProperties"})
_PHYSICS = frozenset({"ModelPhysics"})
_CO2 = frozenset({"CO2Params"})
_ARCH_AND_STEBBS = _ARCH | _STEBBS
_VEGETATED = frozenset({"EvetrProperties", "DectrProperties", "GrassProperties"})
_ARCH_STEBBS_SNOW = _ARCH_AND_STEBBS | frozenset({"SnowParams"})
# Category 1 of #1256: the fused names of the physics options, the land-cover
# surfaces, their LAI blocks, the snow parameters and the roof and wall layers
# (which carry their own copies of three surface fields).
_CATEGORY1_OWNERS = _PHYSICS | frozenset({
    "PavedProperties",
    "BldgsProperties",
    "EvetrProperties",
    "DectrProperties",
    "GrassProperties",
    "BsoilProperties",
    "WaterProperties",
    "LAIParams",
    "SnowParams",
    "RoofLayer",
    "WallLayer",
})
# Guards whose value conversion runs in a separate step from the pure key
# rename: setpoint profiles split in 2026.1 -> 2026.4, the STEBBS master
# toggle decomposes in _apply_stebbs_physics_fold, and day/night profiles
# scale in 2026.6.dev24.
_DEV5_RENAMES_GUARDS = frozenset({"setpoint_profile_split", "stebbs_master_toggle"})
_CAT1_RENAMES_GUARDS = frozenset({"stebbs_master_toggle"})
_CO2_RENAMES_GUARDS = frozenset({"day_night_profile_scale"})


def _ledger_containers(
    cfg: dict, owners: frozenset[str]
) -> Iterable[tuple[str, str, dict]]:
    """Yield ``(class name, location, mapping)`` for each held *owners* node."""
    for cls, where, node in ledger.nodes(cfg):
        if cls in owners:
            yield cls, where, node


def _apply_ledger_renames(
    cfg: dict,
    v_from: str,
    v_to: str,
    owners: frozenset[str],
    *,
    include_guards: frozenset[str] = frozenset(),
) -> None:
    """Apply the field-name ledger's renames after *v_from* up to *v_to*.

    The renames come from :func:`ledger.renames_between`, one hop at a
    time in the order the ledger records them, for every node of the model
    classes named in *owners*. Each hop goes through ``_rename_field``, which
    is logged and refuses a hop whose target is already held.
    """
    for cls, where, node in _ledger_containers(cfg, owners):
        for old, new in ledger.renames_between(
            cls, v_from, v_to, include_guards=include_guards
        ):
            _rename_field(node, old, new, cls, where)


def _apply_first_ledger_renames_strict(
    cfg: dict,
    v_from: str,
    v_to: str,
    owners: frozenset[str],
    ref: str,
    *,
    include_guards: frozenset[str] = frozenset(),
) -> None:
    """Apply change *ref*'s first ledger rename of each field, keeping key order.

    The pairs come from :func:`ledger.first_renames`: a field the document
    spells by its *v_from* name takes one hop if *ref* made it, and every
    other hop is left to the handlers that follow. The new key takes the old
    key's place in its mapping. A hop whose target is already held is refused,
    as in ``_rename_field``.
    """
    for cls, where, node in _ledger_containers(cfg, owners):
        for old, new in ledger.first_renames(
            cls, v_from, v_to, ref, include_guards=include_guards
        ):
            _rename_field(node, old, new, cls, where)


def _apply_ledger_drops(
    cfg: dict, v_from: str, v_to: str, owners: frozenset[str]
) -> None:
    """Drop every unguarded field retired in *(v_from, v_to]* for *owners*."""
    for cls, where, node in _ledger_containers(cfg, owners):
        for name, reason in ledger.retired_between(cls, v_from, v_to):
            _drop_obsolete_field(node, name, reason, cls, where)


def _apply_co2params_renames(cfg: dict) -> None:
    """Apply the gh#1688 CO2Params naming-convention completion."""
    _apply_ledger_renames(
        cfg,
        "2026.6.dev2",
        "2026.6.dev3",
        _CO2,
        include_guards=_CO2_RENAMES_GUARDS,
    )


_PROFILE_RENAME_PAIRS: tuple[tuple[str, float], ...] = (
    (ledger.bridge_columns("ArchetypeProperties")["setpoint_temperature_heating_air"], 18.0),
    (ledger.bridge_columns("ArchetypeProperties")["setpoint_temperature_cooling_air"], 27.0),
)

_STEBBS_MASTER_ALIAS_KEYS = ledger.spellings_of("ModelPhysics", "stebbs")


def _stebbs_master_aliases(physics: dict) -> list[str]:
    """Return present flat STEBBS master-toggle spellings."""
    return [key for key in _STEBBS_MASTER_ALIAS_KEYS if key in physics]


def _reject_duplicate_stebbs_master_aliases(physics: dict) -> list[str]:
    """Reject ambiguous STEBBS master-toggle aliases and return the winner."""
    aliases = _stebbs_master_aliases(physics)
    if len(aliases) > 1:
        raise YamlUpgradeError(
            "Multiple legacy STEBBS master aliases "
            f"({', '.join(aliases)}) are present. Use only one spelling."
        )
    return aliases


# ---------------------------------------------------------------------------
# Handlers
# ---------------------------------------------------------------------------


def _strip_internal_only_fields(cfg: dict) -> dict:
    """Drop the private `_yaml_path` / `_auto_generate_annotated` stragglers.

    These are session-only fields set by `SUEWSConfig.from_yaml`; any YAML
    produced by a pre-#1289 release that still carries them would be rejected
    by the current validator. Safe to run on every upgrade path as a no-op
    when absent.
    """
    cfg.pop("_yaml_path", None)
    cfg.pop("_auto_generate_annotated", None)
    return cfg


def _identity(cfg: dict) -> dict:
    """Return the config after the defensive strip (schema version matches)."""
    validate_active_soil_depth_raw(cfg)
    cfg = _strip_internal_only_fields(cfg)
    _apply_ledger_drops(cfg, "2026.4", "2026.5", _ARCH_AND_STEBBS)
    return cfg


def _january_ten_minute_profile_default() -> dict:
    """Return release 2026.1.28's constructor default for ``TenMinuteProfile``.

    That release turned an empty mapping (``{}``) given for a
    ``TenMinuteProfile`` field, ``HeatingSetpointTemperature`` and
    ``CoolingSetpointTemperature`` included, into a uniform ``1/144`` value
    in each of the 144 ten-minute bins of both day types
    (``TenMinuteProfile.__init_default_values__`` in
    ``src/supy/data_model/core/profile.py`` at tag 2026.1.28).
    """
    bins = {str(i): 1.0 / 144.0 for i in range(1, 145)}
    return {"working_day": dict(bins), "holiday": dict(bins)}


def _coerce_finite_profile_scalar(value: object) -> float | None:
    """Read a numeric YAML scalar, including quoted numbers but excluding flags."""
    if isinstance(value, bool) or not isinstance(value, (int, float, str)):
        return None
    try:
        number = float(value)
    except (ValueError, OverflowError):
        return None
    return number if math.isfinite(number) else None


def _split_profile_fields(building_archetype: dict) -> bool:
    """Split pre-#1261 profile-shaped setpoint fields into scalar + Profile.

    Before PR #1261, `HeatingSetpointTemperature` / `CoolingSetpointTemperature`
    held a `{working_day, holiday}` day-profile dict. After the split the
    scalar field carries a single temperature and the schedule moves to a new
    `*Profile` sibling. This function keeps the user's hourly values intact by
    relocating them and synthesising a scalar from the earliest working-day
    bin (falling back to a fixed number if the profile gives none).
    An empty mapping, which release 2026.1.28 read as its default profile,
    is materialised as that profile first and takes the same fixed number.

    Returns True iff at least one profile-shaped field was actually relocated
    into a `*Profile` sibling. Callers use this signal to decide whether the
    upgraded config should be flipped to `setpointmethod = 2` (SCHEDULED):
    pre-2026.1 YAMLs only carry scalar setpoints, and flipping their
    `setpointmethod` silently replaces the user's constant setpoints with the
    off-default profiles baked into `HeatingSetpointProfile` /
    `CoolingSetpointProfile` (heating 0 C, cooling 100 C).

    gh#2711: when the `*Profile` destination is already set, the split would
    replace one profile the user wrote with another, so it stops with
    `YamlUpgradeError` naming both values instead. Every pair is checked
    before anything is moved.
    """
    if not isinstance(building_archetype, dict):
        return False
    to_split: list[tuple[str, float, dict, bool]] = []
    for name, default_scalar in _PROFILE_RENAME_PAIRS:
        old = building_archetype.get(name)
        if not isinstance(old, dict):
            continue
        # An empty mapping was the release's whole default profile, not an
        # absent one: materialise it so the schedule it ran with survives.
        materialised = old == {}
        if materialised:
            old = _january_ten_minute_profile_default()
        elif "working_day" not in old and "holiday" not in old:
            continue
        destination = name + "Profile"
        if building_archetype.get(destination) is not None:
            raise YamlUpgradeError(
                f"building_archetype: {name!r} holds a day profile, which the "
                f"conversion moves to {destination!r}, but {destination!r} is "
                f"already set. {name}: {old!r}; {destination}: "
                f"{building_archetype[destination]!r}. Keep only one of the two "
                "profiles and convert again."
            )
        to_split.append((name, default_scalar, old, materialised))
    split_any = False
    for name, default_scalar, old, materialised in to_split:
        building_archetype[name + "Profile"] = old
        scalar = default_scalar
        working_day = old.get("working_day")
        # A materialised default profile holds no setpoint the user chose;
        # the scalar takes the fixed number instead of 1/144.
        if not materialised and isinstance(working_day, dict) and working_day:
            # Keep the original profile for path-specific validation later.
            try:
                bins = normalise_ten_minute_profile_mapping(working_day)
            except ValueError:
                seed = None
            else:
                first = min(bins, key=int)
                seed = bins[first]
                if isinstance(seed, bool):
                    # January read slots through float(). Retain that schedule
                    # value without treating a flag as the new scalar setpoint.
                    bins[first] = float(seed)
                    building_archetype[name + "Profile"] = {**old, "working_day": bins}
            first_value = _coerce_finite_profile_scalar(seed)
            if first_value is not None:
                scalar = first_value
            elif isinstance(seed, int) and not isinstance(seed, bool):
                # Keep out-of-range integers for the field validator to report.
                scalar = seed
            elif seed is not None and (not isinstance(seed, str) or seed.strip()):
                _advise(
                    f"[yaml-upgrade]   {name!r}: first working-day value {seed!r} "
                    f"cannot seed a finite setpoint. Keeping the profile and "
                    f"using the default scalar {default_scalar}."
                )
        building_archetype[name] = {"value": scalar}
        _log(
            f"[yaml-upgrade]   split {name!r} profile -> {name + 'Profile'!r} "
            f"(scalar seeded to {scalar})"
        )
        split_any = True
    return split_any


_SETPOINT_METHOD_SCHEDULED = 2


def _select_scheduled_setpoint_method(cfg: dict) -> None:
    """Select the scheduled setpoint method after a profile split (gh#2711).

    A split setpoint profile is only used when `model.physics.setpointmethod`
    is 2 (scheduled). When the file does not set the method, it is set to 2.
    When the file already sets it to 2, the entry (value and any `ref`) is
    kept as written. Any other value the user wrote is not replaced: the
    conversion stops with `YamlUpgradeError` naming both values.
    """
    physics = cfg.setdefault("model", {}).setdefault("physics", {})
    existing = physics.get(ledger.bridge_columns("ModelPhysics")["setpoint"])
    raw = existing.get("value") if isinstance(existing, dict) else existing
    if raw is None:
        if isinstance(existing, dict):
            existing["value"] = _SETPOINT_METHOD_SCHEDULED
        else:
            physics[ledger.bridge_columns("ModelPhysics")["setpoint"]] = {"value": _SETPOINT_METHOD_SCHEDULED}
        _log(
            "[yaml-upgrade]   set 'model.physics.setpointmethod' to "
            f"{_SETPOINT_METHOD_SCHEDULED} (scheduled) for the split setpoint "
            "profile"
        )
        return
    if (
        isinstance(raw, (int, float))
        and not isinstance(raw, bool)
        and raw == _SETPOINT_METHOD_SCHEDULED
    ):
        return
    raise YamlUpgradeError(
        f"model.physics.setpointmethod is {raw!r}, but the heating or cooling "
        "setpoint in building_archetype holds a day profile, which the "
        f"conversion moves to a '*Profile' field that is only used with "
        f"setpointmethod {_SETPOINT_METHOD_SCHEDULED} (scheduled). Keep one: "
        f"set setpointmethod to {_SETPOINT_METHOD_SCHEDULED} to use the "
        f"profile, or give the setpoint a single value to keep setpointmethod "
        f"{raw!r}; then convert again."
    )


def _migrate_2025_11_to_2026_1(cfg: dict) -> dict:
    """Bring a 2025.11-shaped YAML to the 2026.1 shape (the #879 delta).

    Applies the `building_archetype.Wallx1`/`Roofx1` -> `*OuterCapFrac`
    renames and the STEBBS clean-up that ran on 2025-11-26 (semantic
    renames to `InitialIndoorTemperature` / `InitialOutdoorTemperature`,
    plus drops of DHWVesselEmissivity, the view-factor fields, the
    surface-temperature runtime state, the split-profile precursors, and
    the physical-constant slots moved internal).

    2025.10.15 YAMLs share the 2025.11.20 layout less the fields
    2025.11.20 added (its other changes, an enum split, tighter bounds and
    new defaults, leave the layout alone), so both route through this
    handler and pick up the same delta; rename/drop helpers no-op when the
    source field is absent.
    """
    cfg = _strip_internal_only_fields(cfg)
    _apply_ledger_renames(cfg, "2025.11", "2026.1", _ARCH_AND_STEBBS)
    _apply_ledger_drops(cfg, "2025.11", "2026.1", _STEBBS | _VEGETATED)
    return cfg


def _apply_arch_ext_renames(cfg: dict) -> None:
    """Rename the eight STEBBS ext fields in place with per-key log lines.

    Using ``_rename_field`` on the ``building_archetype`` container is what
    makes each rename visible to the ``TestNoSilentFieldDrops`` audit.
    """
    _apply_ledger_renames(
        cfg, "2026.4", "2026.5", _ARCH, include_guards=_DEV5_RENAMES_GUARDS
    )


def _apply_modelphysics_suffix_renames(cfg: dict) -> None:
    """Apply the 15 Category 2+3 renames under ``model.physics`` in place.

    Per-field logging via ``_rename_field`` keeps each rename visible to
    the ``TestNoSilentFieldDrops`` audit.
    """
    _apply_ledger_renames(
        cfg, "2026.4", "2026.5", _PHYSICS, include_guards=_DEV5_RENAMES_GUARDS
    )


# gh#1456: dev12 -> dev13 STEBBS flat -> nested fold.
#
# The five non-master STEBBS switches move under model.physics.stebbs at the
# leaf names the ledger gives (see _stebbs_physics_leaf_renames); the master
# toggle (`stebbs`, a tri-state integer) is decomposed into
# stebbs.enabled + stebbs.parameters. When this fold runs after the
# dev11 -> dev12 Column D straggler renames the flat capacitance key is
# already spelled `capacitance`; the older `outer_cap_fraction` / fused
# `rcmethod` spellings are accepted too so a hand-written legacy YAML still
# folds. All three relocate to stebbs.capacitance.
@cache
def _stebbs_physics_leaf_renames() -> tuple[tuple[str, str], ...]:
    """Return ``(spelling, leaf)`` for every flat STEBBS switch the fold moves.

    Read from the field-name ledger: each ``ModelPhysics`` spelling whose
    field folds to ``stebbs.<leaf>`` (``rcmethod``, ``rc_method``,
    ``outer_cap_fraction`` and ``capacitance`` all reach
    ``stebbs.capacitance``). The tri-state master toggle (``stebbs.enabled``)
    is left out: splitting its value stays handler code. The fold also
    accepts these spellings inside an already nested block. The ledger dates
    the fold at 2026.5 (its development steps were collapsed there), and the
    view is read at that version so a later fold cannot change this step.
    """
    return tuple(
        (spelling, path.split(".", 1)[1])
        for spelling, path in ledger.folds_for("ModelPhysics", "2026.5").items()
        if path.startswith("stebbs.") and path != "stebbs.enabled"
    )


def _stebbs_flat_leaf_siblings(physics: dict) -> list[str]:
    """Return flat STEBBS leaf keys present beside a nested ``stebbs`` block."""
    return sorted(
        {
            old_key
            for old_key, _leaf in _stebbs_physics_leaf_renames()
            if old_key in physics
        }
    )


def _stebbs_leaf_alias_conflicts(physics: dict) -> list[tuple[str, list[str]]]:
    """Return flat STEBBS alias groups that would collide after folding."""
    present_by_leaf: dict[str, list[str]] = {}
    for old_key, nested_leaf in _stebbs_physics_leaf_renames():
        if old_key in physics:
            present_by_leaf.setdefault(nested_leaf, []).append(old_key)
    return [
        (leaf, sorted(keys))
        for leaf, keys in sorted(present_by_leaf.items())
        if len(keys) > 1
    ]


def _format_stebbs_leaf_alias_conflicts(
    conflicts: list[tuple[str, list[str]]],
) -> str:
    """Format colliding flat STEBBS aliases for migration errors."""
    return "; ".join(
        f"{', '.join(keys)} -> stebbs.{leaf}" for leaf, keys in conflicts
    )


# Readable names the June 2026.6.5 release resolved for the flat master
# toggle before decomposing it (case-insensitive, surrounding blanks ignored).
_STEBBS_MASTER_NAMES = {"none": 0, "default": 1, "provided": 2}


def _decompose_stebbs_master_value(entry):
    """Decompose a legacy flat `stebbs` master toggle into (enabled, params).

    Returns RefValue-wrapped scalars. 0 -> (False, 1); 1 -> (True, 1);
    2 -> (True, 2). The readable names ``none``, ``default`` and
    ``provided`` stand for 0, 1 and 2, as in the release that accepted them.
    """
    ref = entry.get("ref") if isinstance(entry, dict) else None

    def _wrapped(value, *, carry_ref=False):
        wrapped = {"value": value}
        if carry_ref and ref is not None:
            wrapped["ref"] = ref
        return wrapped

    if isinstance(entry, dict) and "value" not in entry:
        raise ValueError(
            "Legacy 'stebbs' mappings must use a 'value' key; use "
            "'stebbs.enabled' / 'stebbs.parameters' for the nested form."
        )

    raw = entry.get("value") if isinstance(entry, dict) and "value" in entry else entry
    if isinstance(raw, str) and raw.strip().lower() in _STEBBS_MASTER_NAMES:
        raw = _STEBBS_MASTER_NAMES[raw.strip().lower()]
    if isinstance(raw, bool):
        code = int(raw)
    elif isinstance(raw, int):
        code = raw
    elif isinstance(raw, float) and raw.is_integer():
        code = int(raw)
    else:
        raise ValueError(
            "Legacy 'stebbs' master toggle expects integer 0, 1, or 2."
        )
    if code == 0:
        return _wrapped(False, carry_ref=True), _wrapped(1)
    if code == 1:
        return _wrapped(True, carry_ref=True), _wrapped(1)
    if code == 2:
        return _wrapped(True, carry_ref=True), _wrapped(2)
    raise ValueError("Legacy 'stebbs' master toggle expects integer 0, 1, or 2.")


def _apply_stebbs_physics_fold(cfg: dict) -> None:
    """Fold the flat STEBBS physics switches under model.physics.stebbs in place.

    gh#1456 dev12 -> dev13. Decomposes the legacy `stebbs` master toggle into
    `stebbs.enabled` + `stebbs.parameters`, and moves outer_cap_fraction /
    rcmethod -> stebbs.capacitance, setpoint / setpointmethod -> stebbs.setpoint,
    and the four same_* switches under the nested object. No-op when the YAML is
    already nested (the master toggle's keys are enabled/parameters/...). Each
    move is logged; no silent drops.
    """
    model = cfg.get("model")
    if not isinstance(model, dict):
        return
    physics = model.get("physics")
    if not isinstance(physics, dict):
        return

    master_aliases = _reject_duplicate_stebbs_master_aliases(physics)
    master_alias = master_aliases[0] if master_aliases else None
    existing = physics.get("stebbs")
    leaf_renames = _stebbs_physics_leaf_renames()
    already_nested = ledger.is_fold_block_mapping("ModelPhysics", "stebbs", existing)

    if already_nested:
        flat_conflicts = _stebbs_flat_leaf_siblings(physics)
        if flat_conflicts:
            raise YamlUpgradeError(
                "Both nested 'stebbs' and flat STEBBS physics switches "
                f"({', '.join(flat_conflicts)}) are present. Use only the "
                "nested 'stebbs' form."
            )
        stebbs_block = existing
    else:
        stebbs_block = {}
        if master_alias is not None:
            enabled, parameters = _decompose_stebbs_master_value(
                physics.pop(master_alias)
            )
            stebbs_block["enabled"] = enabled
            stebbs_block["parameters"] = parameters
            _log(
                f"[yaml-upgrade]   decomposed {master_alias!r} master toggle -> "
                "'stebbs.enabled' + 'stebbs.parameters'"
            )

    nested_conflicts = _stebbs_leaf_alias_conflicts(stebbs_block)
    if nested_conflicts:
        raise YamlUpgradeError(
            "Multiple nested STEBBS physics switches map to the same nested leaf "
            f"({_format_stebbs_leaf_alias_conflicts(nested_conflicts)}). Use only "
            "one spelling."
        )

    leaf_conflicts = _stebbs_leaf_alias_conflicts(physics)
    if leaf_conflicts:
        raise YamlUpgradeError(
            "Multiple flat STEBBS physics switches map to the same nested leaf "
            f"({_format_stebbs_leaf_alias_conflicts(leaf_conflicts)}). Use only "
            "one spelling."
        )

    for old_nested, nested_leaf in leaf_renames:
        if old_nested == nested_leaf or old_nested not in stebbs_block:
            continue
        if nested_leaf in stebbs_block:
            stebbs_block.pop(old_nested)
            _advise(
                f"[yaml-upgrade]   rename 'stebbs.{old_nested}' -> "
                f"'stebbs.{nested_leaf}' skipped (target already present, "
                f"dropping stale 'stebbs.{old_nested}' value)"
            )
        else:
            stebbs_block[nested_leaf] = stebbs_block.pop(old_nested)
            _log(
                f"[yaml-upgrade]   renamed 'stebbs.{old_nested}' -> "
                f"'stebbs.{nested_leaf}'"
            )

    for old_flat, nested_leaf in leaf_renames:
        if old_flat in physics:
            if nested_leaf in stebbs_block:
                physics.pop(old_flat)
                _advise(
                    f"[yaml-upgrade]   rename {old_flat!r} -> "
                    f"'stebbs.{nested_leaf}' skipped (target already present, "
                    f"dropping stale {old_flat!r} value)"
                )
            else:
                stebbs_block[nested_leaf] = physics.pop(old_flat)
                _log(
                    f"[yaml-upgrade]   moved {old_flat!r} -> 'stebbs.{nested_leaf}'"
                )

    if stebbs_block:
        physics["stebbs"] = stebbs_block


def _migrate_2026_4_to_2026_5(cfg: dict) -> dict:
    """Upgrade 2026.4-shaped YAMLs to the ``2026.5`` schema.

    Applies Category 1 of #1256: 59 fused compound field names in
    ``ModelPhysics`` / ``SurfaceProperties`` / ``LAIParams`` /
    ``VegetatedSurfaceProperties`` / ``EvetrProperties`` /
    ``DectrProperties`` / ``SnowParams`` rewritten to ``snake_case``
    (e.g. ``netradiationmethod`` -> ``net_radiation_method``,
    ``soildepth`` -> ``soil_depth``, ``baset`` -> ``base_temperature``,
    ``crwmax`` -> ``water_holding_capacity_max``). The renames are read
    from the field-name ledger (``field_names``): each field of the
    Category 1 owner classes takes its first rename after 2026.4, in
    place; the handlers that follow take the later hops.
    """
    cfg = _strip_internal_only_fields(cfg)
    _apply_first_ledger_renames_strict(
        cfg,
        "2026.4",
        "2026.5",
        _CATEGORY1_OWNERS,
        "#1256",
        include_guards=_CAT1_RENAMES_GUARDS,
    )
    return cfg


def _apply_stebbs_snake_renames(cfg: dict) -> None:
    """Apply gh#1334 STEBBS + Snow + Archetype PascalCase -> snake_case in place.

    Walks three containers under ``site.properties``:

    * ``building_archetype`` — 62 PascalCase ArchetypeProperties fields
      (plus the eight ``WallExternal``/``RoofExternal`` intermediate pairs
      from the Cat 5 gh#1327 sweep) rewritten to snake_case.
    * ``stebbs`` — 50 StebbsProperties fields rewritten to snake_case.
    * ``snow`` — 11 snake_case -> snake_case clean-ups (semantic fix for
      ``precip_limit`` -> ``temperature_rain_snow_threshold`` plus
      clarity renames for ``tau_a/f/r``, ``snowprof_24hr``,
      ``narp_emis_snow``, ``temp_melt_factor``, ``rad_melt_factor``).

    Each rename flows through ``_rename_field`` so a per-field log line
    is emitted (``TestNoSilentFieldDrops`` enforces this).
    """
    _apply_ledger_renames(
        cfg,
        "2026.4",
        "2026.5",
        _ARCH_STEBBS_SNOW,
        include_guards=_DEV5_RENAMES_GUARDS,
    )


def _apply_hot_water_unification_renames(cfg: dict) -> None:
    """Apply gh#1334 follow-through dev3 -> dev4 hot-water prefix unification.

    Rewrites the thirteen STEBBS ``dhw_*`` / ``water_tank_*`` fields
    and the one ArchetypeProperties ``water_tank_water_volume`` field
    to the unified ``hot_water_*`` prefix. Tank vs vessel separation is
    preserved through ``_tank_`` / ``_vessel_`` component qualifiers.

    Each rename flows through ``_rename_field`` so a per-field log line
    is emitted (``TestNoSilentFieldDrops`` enforces this).
    """
    _apply_ledger_renames(
        cfg,
        "2026.4",
        "2026.5",
        _ARCH_AND_STEBBS,
        include_guards=_DEV5_RENAMES_GUARDS,
    )


def _apply_forcing_subobject_restructure(cfg: dict) -> dict:
    """Move ``model.control.forcing_file`` under ``model.control.forcing.file``.

    gh#1372: introduces a ForcingControl sub-object so future forcing-related
    fields (gh#1373 disaggregation; resampling policy) have a stable home.
    The old value is preserved verbatim under ``forcing.file``: bare string,
    list of strings, or ``{value: ...}`` RefValue mapping all round-trip.
    Refuses ``forcing_file`` beside ``forcing.file`` via the ledger clash check.
    """
    old_forcing, (container, leaf) = next(
        iter(ledger.fold_targets("ModelControl").items())
    )
    model = cfg.get("model")
    if not isinstance(model, dict):
        return cfg
    control = model.get("control")
    if not isinstance(control, dict):
        return cfg
    if old_forcing not in control:
        return cfg
    _refuse_node_clashes(control, "ModelControl", "model.control")
    forcing = control.get(container, {})
    if not isinstance(forcing, dict):
        raise YamlUpgradeError(
            "model.control.forcing is not a mapping, so 'forcing_file' has no "
            "'forcing.file' to move to; remove one of them."
        )
    control[container] = forcing
    forcing[leaf] = control.pop(old_forcing)
    _log("Migrated model.control.forcing_file -> model.control.forcing.file (gh#1372)")
    return cfg


def _take_legacy_output(control, old_output):
    """After entry clash checks, migrate a block or drop a string selector."""
    if not isinstance(control[old_output], (str, dict)):
        raise YamlUpgradeError(f"model.control.{old_output} must be a string or a mapping")
    return control.pop(old_output)


def _apply_output_subobject_restructure(cfg: dict) -> dict:
    """Move ``model.control.output_file`` under ``model.control.output``.

    gh#1372 follow-up: introduces an OutputControl sub-object so the
    ``model.control`` surface is uniform with the new ``forcing:`` block.
    The dict form is preserved verbatim under ``output``, with the inner
    ``"path"`` field renamed to ``"dir"`` through the ledger (so ``path`` beside
    ``dir`` is refused). The legacy string form (silently ignored since
    2025.10.15) is dropped with a logged reason. The entry scan refuses
    competing non-string values before this step. A string selector beside
    ``output`` can still reach this step and is discarded.
    """
    output, old_output = ledger.spellings_of("ModelControl", "output")
    model = cfg.get("model")
    if not isinstance(model, dict):
        return cfg
    control = model.get("control")
    if not isinstance(control, dict):
        return cfg
    if old_output not in control:
        return cfg

    legacy = _take_legacy_output(control, old_output)

    if output in control:
        _log(
            "[yaml-upgrade]   dropped 'output_file' (already migrated; "
            "'output' key wins)"
        )
        return cfg

    if isinstance(legacy, dict):
        migrated = dict(legacy)
        if _rename_field(
            migrated,
            ledger.bridge_columns("OutputControl")["dir"],
            "dir",
            "OutputControl",
            "model.control.output_file",
        ):
            _log("[yaml-upgrade]   renamed 'output_file.path' -> 'output.dir'")
        control[output] = migrated
        _log(
            "[yaml-upgrade]   migrated 'output_file' (dict) -> 'output' "
            "sub-object (gh#1372)"
        )
        return cfg

    # Legacy string form (e.g. output_file: "output.txt"): drop with reason.
    _log(
        "[yaml-upgrade]   dropped 'output_file' string value "
        f"({legacy!r}); use the 'output:' sub-object"
    )
    return cfg


def _apply_arch_rule2_renames(cfg: dict) -> None:
    """Apply Rule 2 reorder for ArchetypeProperties material/optical fields.

    The convention's Rule 2 (`.claude/rules/naming-convention.md`) puts the
    physical quantity first (``thickness_wall_outer`` not
    ``wall_external_thickness``); the layer-to-insulation qualifier moves
    from ``external`` to ``outer``; the ``effective_`` qualifier on the
    conductivity rows is dropped; and the heat-capacity distribution rows
    take the ``fraction_*`` non-physical category prefix.

    Each rename flows through ``_rename_field`` so a per-field log line
    is emitted (``TestNoSilentFieldDrops`` enforces this).
    """
    _apply_ledger_renames(
        cfg, "2026.4", "2026.5", _ARCH, include_guards=_DEV5_RENAMES_GUARDS
    )


def _apply_naming_completion_renames(cfg: dict) -> None:
    """Apply the dev10 -> dev11 naming-convention completion.

    Two independent rename groups shipped together (gh#1392 + gh#1394):
    ArchetypeProperties Tier-1 completion on the ``building_archetype``
    container (plus the ``building_type`` drop and the wall/roof
    heat-capacity-fraction outer->external move from the Reading STEBBS
    team review), and StebbsProperties Rule-2 reorder on the ``stebbs``
    container. Renames are pure key reorders; ``building_type`` is dropped
    with a logged reason. Runs after every earlier rename layer so it sees
    the snake_case names those layers produce.

    Each rename flows through ``_rename_field`` so a per-field log line
    is emitted (``TestNoSilentFieldDrops`` enforces this).
    """
    _apply_ledger_renames(
        cfg,
        "2026.4",
        "2026.5",
        _ARCH_AND_STEBBS,
        include_guards=_DEV5_RENAMES_GUARDS,
    )
    _apply_ledger_drops(cfg, "2026.4", "2026.5", _ARCH_AND_STEBBS)


def _apply_stebbs_straggler_renames(cfg: dict) -> None:
    """Apply the dev11 -> dev12 STEBBS / Archetype Column D alignment.

    The original four compound-noun stragglers kept at dev9 (gh#1392) plus the
    sixteen-field Column D alignment confirmed by the Reading STEBBS team review
    (D. Hertwig / S. Rognone, 2026-05). The ten StebbsProperties renames apply
    to the ``stebbs`` container; the six ArchetypeProperties renames
    (qualifier-first powers + setpoints/profiles) apply to the
    ``building_archetype`` container. The single ModelPhysics rename
    (``outer_cap_fraction`` -> ``capacitance``) applies to the top-level
    ``model.physics`` container. Pure key reorders. Runs after every earlier
    rename layer so it sees the snake_case names those layers produce.

    Each rename flows through ``_rename_field`` so a per-field log line is
    emitted (``TestNoSilentFieldDrops`` enforces this).
    """
    _apply_ledger_renames(
        cfg,
        "2026.4",
        "2026.5",
        _ARCH_AND_STEBBS | _PHYSICS,
        include_guards=_DEV5_RENAMES_GUARDS,
    )


# gh#1495 dev13 -> dev14: the frontal_area_index readable selector dropped
# its synonym string aliases. Map any retired alias to the canonical
# observed/modelled value so an older YAML keeps loading.
_FAI_ALIAS_CANONICAL: dict[str, str] = {
    "provided": "observed",
    "use_provided": "observed",
    "simple_scheme": "modelled",
}


def _apply_fai_alias_canonicalisation(cfg: dict) -> None:
    """Rewrite retired frontal_area_index string aliases in place.

    gh#1495 dev13 -> dev14. The ``frontal_area_index`` readable selector was
    reduced to the canonical ``observed`` / ``modelled`` pair; the synonym
    aliases ``provided`` / ``use_provided`` / ``simple_scheme`` are no longer
    accepted. An older YAML that used a synonym is rewritten to its canonical
    replacement (``provided`` / ``use_provided`` -> ``observed``,
    ``simple_scheme`` -> ``modelled``) so it still loads. Integer values and
    already-canonical names are untouched.
    """
    model = cfg.get("model")
    if not isinstance(model, dict):
        return
    physics = model.get("physics")
    if not isinstance(physics, dict):
        return
    entry = physics.get("frontal_area_index")
    wrapped = isinstance(entry, dict) and "value" in entry
    raw = entry["value"] if wrapped else entry
    if not isinstance(raw, str):
        return
    canonical = _FAI_ALIAS_CANONICAL.get(raw.strip().lower())
    if canonical is None:
        return
    if wrapped:
        entry["value"] = canonical
    else:
        physics["frontal_area_index"] = canonical
    _log(
        f"[yaml-upgrade]   frontal_area_index {raw!r} -> {canonical!r} "
        "(retired synonym alias canonicalised)"
    )


def _migrate_2026_5_to_current(cfg: dict) -> dict:
    """Upgrade 2026.5-shaped YAMLs to the current schema.

    Chains the dev-label deltas:

    * 2026.5 -> 2026.5.dev1 (Category 5 of #1256, gh#1327): eight STEBBS
      ``ArchetypeProperties`` ``ext`` fields rewritten to ``External``.
    * 2026.5.dev1 -> 2026.5.dev2 (Categories 2 + 3 of #1256, gh#1321):
      15 ``ModelPhysics`` fields with the redundant ``_method`` /
      ``_model`` suffix dropped and/or domain abbreviations expanded.
    * 2026.5.dev2 -> 2026.5.dev3 (gh#1334): full STEBBS + Snow YAML
      surface converted to snake_case (124 renames).
    * 2026.5.dev3 -> 2026.5.dev4 (gh#1334 follow-through): hot-water
      prefix unification (14 renames).
    * 2026.5.dev4 -> 2026.5.dev5 (gh#972): nested physics acceptance
      widening, identity migration.
    * 2026.5.dev5 -> 2026.5.dev6 (gh#1333): site-level completeness
      validator tightening, identity migration.
    * 2026.5.dev6 -> 2026.5.dev7 (naming convention Rule 2):
      ArchetypeProperties bulk-material and surface optical fields
      reordered to ``<quantity>_<component>_<sub_class>`` (44 renames).
    * 2026.5.dev7 -> 2026.5.dev8 (PR#1395 registry refresh):
      identity migration (canonical rename registries refreshed,
      YAML surface unchanged).
    * 2026.5.dev8 -> 2026.5.dev9 (gh#1372): cumulative model.control
      restructure - forcing_file -> forcing.file, then output_file ->
      output (with inner path -> dir, legacy string form dropped).
    * 2026.5 (release 2026.6.5): OHMIncQF written inside the storage heat
      block moved to the flat ``model.physics.ohm_inc_qf``.
    * 2026.5 -> 2026.6.dev1 (#1570): the SPARTACUS direct fraction copied
      from ``sites[*].properties.spartacus`` to ``model.physics``.
    * 2026.6.dev2 -> 2026.6.dev3 (gh#1688): the omitted CO2Params fields
      renamed to convention-compliant identifiers while preserving values.
    * 2026.6.dev4 -> 2026.6.dev5 (#1832): the shortwave text selector
      renamed to ``perez`` without changing numeric option 3.
    * 2026.6.dev5 -> 2026.6.dev6 (#1974): default-backed
      ``output.include_provisional`` added; YAML content unchanged.
    * 2026.6.dev6 -> 2026.6.dev7 (#2001): the CO2 point source written
      as 0.0 wherever it was absent or null, the value the model received.
    * 2026.6.dev7 -> 2026.6.dev8 (#2001): a null ``initial_states.snowalb``
      dropped, so the default 0.5 applies; a null vegetation ``sdd_id`` or
      water ``flowchange`` written as 0.0, the value the model received.

    Each rename flows through ``_rename_field`` so a dedicated log line
    is emitted per field - ``TestNoSilentFieldDrops`` enforces that. The
    loader reads only the current spellings, so this migrator is the one
    place older names are brought to today's.

    Under the dev-label convention
    (``.claude/rules/python/schema-versioning.md``) the release PR will
    collapse all dev-label steps into a single ``(<prev>, 2026.5)`` migration.
    """
    cfg = _strip_internal_only_fields(cfg)
    _apply_arch_ext_renames(cfg)
    _apply_modelphysics_suffix_renames(cfg)
    _apply_stebbs_snake_renames(cfg)
    _apply_hot_water_unification_renames(cfg)
    _apply_arch_rule2_renames(cfg)
    _apply_forcing_subobject_restructure(cfg)
    _apply_output_subobject_restructure(cfg)
    _apply_naming_completion_renames(cfg)
    _apply_stebbs_straggler_renames(cfg)
    _apply_stebbs_physics_fold(cfg)
    _apply_fai_alias_canonicalisation(cfg)
    _apply_co2params_renames(cfg)
    _apply_legacy_nested_storage_heat_qf(cfg)
    cfg = _migrate_2026_5_to_2026_6_dev1(cfg)
    return _migrate_2026_6_dev3_to_current(cfg)


def _raw_refvalue(value):
    """Unwrap a YAML RefValue-shaped mapping without normalising nested blocks."""
    if isinstance(value, dict) and "value" in value:
        return value["value"]
    return value


def _normalise_legacy_kdown_direct_fraction(value):
    """Return a comparable key for raw legacy direct-fraction values."""
    try:
        return float(value)
    except (TypeError, ValueError, OverflowError):
        try:
            hash(value)
        except TypeError:
            return repr(value)
        return value


def _find_legacy_spartacus_kdown_direct_fractions(values):
    """Return legacy SPARTACUS direct-fraction values in raw YAML."""
    fractions = []
    sites = values.get("sites") if isinstance(values, dict) else None
    if not isinstance(sites, list):
        return fractions
    for site in sites:
        if not isinstance(site, dict):
            continue
        spartacus = (
            site.get("properties", {})
            .get("spartacus", {})
            if isinstance(site.get("properties"), dict)
            else {}
        )
        if isinstance(spartacus, dict) and "sw_dn_direct_frac" in spartacus:
            fractions.append(_raw_refvalue(spartacus["sw_dn_direct_frac"]))
    return fractions


def _raw_physics_has_kdown_direct_fraction(physics):
    """Detect new direct-fraction spellings in a raw ``model.physics`` dict."""
    if not isinstance(physics, dict):
        return False
    if any(
        key in physics
        for key in (
            "kdown_split_constant_direct_fraction",
            "sw_dn_direct_frac",
        )
    ):
        return True
    split = physics.get("kdown_split_method")
    if not isinstance(split, dict):
        return False
    constant = split.get("constant")
    return isinstance(constant, dict) and any(
        key in constant
        for key in ("sw_dn_direct_frac",)
    )


def _apply_spartacus_kdown_direct_fraction_move(cfg: dict) -> dict:
    """Copy the 2026.5 ``spartacus.sw_dn_direct_frac`` into ``model.physics``.

    2026.6.dev1 (#1570) moved the direct/diffuse split fraction from
    ``sites[*].properties.spartacus`` to ``model.physics``. Until this step
    existed the loader made the copy at parse time; the logic is that
    validator's, unchanged: a value already under ``model.physics`` wins,
    distinct per-site values are refused, and one value is written to the
    flat ``model.physics.sw_dn_direct_frac`` field.
    """
    if not isinstance(cfg, dict):
        return cfg
    model = cfg.setdefault("model", {})
    if not isinstance(model, dict):
        return cfg
    physics = model.setdefault("physics", {})
    if not isinstance(physics, dict) or _raw_physics_has_kdown_direct_fraction(
        physics
    ):
        return cfg

    legacy_fractions = _find_legacy_spartacus_kdown_direct_fractions(cfg)
    if legacy_fractions:
        distinct_fractions = {
            _normalise_legacy_kdown_direct_fraction(fraction)
            for fraction in legacy_fractions
        }
        if len(distinct_fractions) > 1:
            raise YamlUpgradeError(
                "Legacy sites[*].properties.spartacus.sw_dn_direct_frac "
                "contains multiple distinct values. Set the shared "
                "model.physics.kdown_split_method.constant.sw_dn_direct_frac "
                "value explicitly before migrating."
            )
        physics["sw_dn_direct_frac"] = legacy_fractions[0]
        _log(
            "[yaml-upgrade] copied sites[*].properties.spartacus.sw_dn_direct_frac "
            "-> model.physics.sw_dn_direct_frac (#1570)"
        )
    return cfg


def _apply_legacy_nested_storage_heat_qf(cfg: dict) -> dict:
    """Move the 2026.5 ``storage_heat.ohm_inc_qf`` to the flat field.

    Release 2026.6.5 (schema 2026.5) read OHMIncQF written inside the
    storage heat block (``storage_heat: {scheme: 1, ohm_inc_qf: 1}``, or
    the ``value`` form, or the fused ``ohmincqf``). Today's forms are the
    flat ``model.physics.ohm_inc_qf`` and ``storage_heat.ohm.include_qf``;
    this writes the flat one, using the fold the loader applied.
    """
    from ...data_model.core.physics_orthogonal import (
        fold_legacy_nested_storage_heat_qf,
    )

    model = cfg.get("model") if isinstance(cfg, dict) else None
    physics = model.get("physics") if isinstance(model, dict) else None
    if not isinstance(physics, dict):
        return cfg
    storage = physics.get("storage_heat")
    if not isinstance(storage, Mapping) or not any(
        key in storage
        for key in ledger.known_spellings("ModelPhysics", "ohm_inc_qf", own_only=True)
    ):
        return cfg
    try:
        fold_legacy_nested_storage_heat_qf(physics, "ModelPhysics")
    except ValueError as exc:
        raise YamlUpgradeError(f"model.physics: {exc}") from exc
    _log(
        "[yaml-upgrade] moved model.physics.storage_heat.ohm_inc_qf "
        "-> model.physics.ohm_inc_qf (2026.5 nested spelling)"
    )
    return cfg


def _migrate_2026_5_to_2026_6_dev1(cfg: dict) -> dict:
    """Move the SPARTACUS direct fraction for the 2026.6.dev1 schema.

    The 2026.6.dev1 YAML delta adds default-backed SPARTACUS controls
    (`kdown_split_method`, forest stream settings, and `vertical_layers.veg_ext`)
    and moves the direct/diffuse split fraction from
    ``sites[*].properties.spartacus`` to ``model.physics``.
    """
    return _apply_spartacus_kdown_direct_fraction_move(cfg)


def _migrate_2026_6_dev1_to_2026_6_dev2(cfg: dict) -> dict:
    """Stamp the DyOHM-building storage-heat selector dev schema.

    The 2026.6.dev2 delta adds the opt-in ``storage_heat=dyohm_building``
    selector. Existing 2026.6.dev1 YAML content does not need reshaping.
    """
    return cfg


def _warn_if_legacy_anohm_selected(cfg: dict) -> None:
    """Warn when a config being upgraded selects storage heat method 3 (AnOHM).

    In releases up to 2026.6.5 (schema ``<= 2026.6.dev2``), Fortran dispatch
    commented out ``StorageHeatMethod == 3`` so code 3 computed zero storage
    heat. Commit 4fd706348d (gh#1573, schema ``2026.6.dev3``) revived AnOHM,
    and schema ``2026.6.dev30`` retired it (gh#2907): validation now refuses
    code 3, so the upgrade says so before the user meets that error. The
    method is not swapped for another, because every alternative changes the
    physics and the choice is the user's.
    """
    from ...data_model.core.physics_orthogonal import coerce_orthogonal_to_flat

    model = cfg.get("model")
    if not isinstance(model, dict):
        return
    physics = model.get("physics")
    if not isinstance(physics, dict):
        return
    for key in ledger.spellings_of("ModelPhysics", "storage_heat"):
        if key not in physics:
            continue
        raw = physics[key]
        if isinstance(raw, bool):
            continue
        val = _detached(raw)
        try:
            val = coerce_orthogonal_to_flat("storage_heat", val)
            val = coerce_nested_to_flat("storage_heat", val)
        except (TypeError, ValueError):
            pass
        seen: set[int] = set()
        while isinstance(val, dict) and id(val) not in seen:
            seen.add(id(val))
            if "scheme" in val:
                val = val["scheme"]
            elif "value" in val:
                val = val["value"]
            else:
                break
        if isinstance(val, str):
            try:
                coerced = coerce_nested_to_flat("storage_heat", val)
                if isinstance(coerced, dict) and "value" in coerced:
                    val = coerced["value"]
            except (TypeError, ValueError):
                pass
        is_anohm = (
            isinstance(val, numbers.Real)
            and not isinstance(val, bool)
            and val == 3
        ) or (isinstance(val, str) and val.strip() == "3")
        if is_anohm:
            _advise(
                "[yaml-upgrade] WARNING: model.physics selects storage heat method 3 "
                "(AnOHM), which has been retired (gh#2907) and is refused at "
                "validation; choose `ohm`, `ehc` or `dyohm` instead."
            )
            return


def _migrate_2026_6_dev2_to_2026_6_dev3(cfg: dict) -> dict:
    """Rename the fourteen CO2Params fields omitted from the #1256 sweep."""
    _apply_co2params_renames(cfg)
    return cfg


def _migrate_2026_6_dev3_to_2026_6_dev4(cfg: dict) -> dict:
    """Preserve YAML content when adding default-backed STEBBS controls.

    The new shading and heating inputs are optional. Model defaults retain
    disabled shading, indoor waste heat and entirely convective heating;
    explicitly supplied controls must also survive the upgrade unchanged.
    """
    return cfg


def _migrate_2026_6_dev4_to_2026_6_dev5(cfg: dict) -> dict:
    """Rename the retired shortwave selector, preserving its reference metadata."""
    model = cfg.get("model")
    if not isinstance(model, dict):
        return cfg
    physics = model.get("physics")
    if not isinstance(physics, dict):
        return cfg
    entry = physics.get("kdown_split_method")
    wrapped = isinstance(entry, dict) and "value" in entry
    raw = entry["value"] if wrapped else entry
    if not isinstance(raw, str) or raw.strip().lower() != "epw":
        return cfg
    if wrapped:
        entry["value"] = "perez"
    else:
        physics["kdown_split_method"] = "perez"
    _log(
        f"[yaml-upgrade]   kdown_split_method {raw!r} -> 'perez' "
        "(renamed selector; numeric option 3 unchanged)"
    )
    return cfg


def _migrate_2026_6_dev5_to_2026_6_dev6(cfg: dict) -> dict:
    """Preserve YAML content when adding ``output.include_provisional``.

    The new switch defaults to false. A YAML whose ``output.groups`` names a
    provisional group still loads (with a warning); saving that group needs
    the switch, which the migration deliberately does not turn on.
    """
    return cfg


_CO2_POINT_SOURCE = "emission_co2_point_source"
_CO2_POINT_SOURCE_LEGACY = ledger.bridge_columns("CO2Params")["emission_co2_point_source"]


def _migrate_2026_6_dev6_to_2026_6_dev7(cfg: dict) -> dict:
    """Write the CO2 point source the model used to receive as 0.0.

    From 2026.6.dev7 the point source is required when the emissions method
    adds it to the CO2 flux (#2001). Before, an absent or null value reached
    the model as 0, so every site gets that 0.0
    written explicitly; a value the user gave is left alone.
    """
    for site in cfg.get("sites", []) or []:
        if not isinstance(site, dict):
            continue
        props = site.setdefault("properties", {})
        if not isinstance(props, dict):
            continue
        emissions = props.setdefault("anthropogenic_emissions", {})
        if not isinstance(emissions, dict):
            continue
        co2 = emissions.setdefault("co2", {})
        if not isinstance(co2, dict):
            continue
        if any(
            _unwrap_scalar(co2.get(name)) is not None
            for name in (_CO2_POINT_SOURCE, _CO2_POINT_SOURCE_LEGACY)
        ):
            continue
        co2.pop(_CO2_POINT_SOURCE_LEGACY, None)
        co2[_CO2_POINT_SOURCE] = {"value": 0.0}
        _log(
            f"[yaml-upgrade]   set {_CO2_POINT_SOURCE!r} to 0.0 "
            "(absent or null; the value the model used)"
        )
    return cfg


def _unwrap_scalar(value):
    """Return the scalar inside a ``{value: ...}`` wrapper, or the value itself."""
    if isinstance(value, dict):
        return value.get("value")
    return value


def _migrate_2026_6_dev7_to_2026_6_dev8(cfg: dict) -> dict:
    """Repair previously emitted nulls without changing the schema lineage.

    From 2026.6.dev8 ``snowalb`` rejects null (#2001). Earlier
    ``suews validate --science-fixes apply`` runs wrote ``snowalb: null`` for
    a snow-free start, so such files would no longer load. Removing the key
    lets the documented default (0.5) apply; a number the user gave is kept.
    Null vegetation ``sdd_id`` and water ``flowchange`` instead receive their
    former effective 0.0 explicitly, retaining any reference metadata.
    """
    def restore_zero(block, name):
        if not isinstance(block, dict) or name not in block:
            return
        entry = block[name]
        if _unwrap_scalar(entry) is not None:
            return
        if isinstance(entry, dict):
            entry["value"] = 0.0
        else:
            block[name] = 0.0
        _log(
            f"[yaml-upgrade]   set {name!r} to 0.0 "
            "(null is no longer accepted; preserve the former effective zero)"
        )

    for site in cfg.get("sites", []) or []:
        if not isinstance(site, dict):
            continue
        states = site.get("initial_states")
        if isinstance(states, dict):
            for surface in ("evetr", "dectr", "grass"):
                restore_zero(states.get(surface), "sdd_id")
            if "snowalb" in states and _unwrap_scalar(states["snowalb"]) is None:
                states.pop("snowalb")
                _log(
                    "[yaml-upgrade]   dropped 'snowalb' "
                    "(null is no longer accepted; the default 0.5 applies)"
                )
        props = site.get("properties")
        if isinstance(props, dict):
            land_cover = props.get("land_cover")
            if isinstance(land_cover, dict):
                restore_zero(land_cover.get("water"), "flowchange")
    return cfg


def _migrate_2026_6_dev6_to_current(cfg: dict) -> dict:
    """Chain the CO2 point source and the null snowalb removal."""
    cfg = _migrate_2026_6_dev6_to_2026_6_dev7(cfg)
    return _migrate_2026_6_dev7_to_2026_6_dev8(cfg)


def _migrate_2026_6_dev5_to_current(cfg: dict) -> dict:
    """Chain the provisional-output switch and all subsequent schema deltas."""
    cfg = _migrate_2026_6_dev5_to_2026_6_dev6(cfg)
    return _migrate_2026_6_dev6_to_current(cfg)


def _migrate_2026_6_dev4_to_current(cfg: dict) -> dict:
    """Chain the shortwave selector rename and all subsequent schema deltas."""
    cfg = _migrate_2026_6_dev4_to_2026_6_dev5(cfg)
    return _migrate_2026_6_dev5_to_current(cfg)


SOIL_MIGRATION_MESSAGE = (
    "This YAML uses observed soil moisture, so it must be converted together "
    "with its legacy xsmd forcing; no output configuration was written. "
    + SOIL_CONVERT_HINT
)
# First schema whose forcing may give bulk Wuh in mm. The unit changed while the
# development label was already dev2, so a dev2 file can hold either unit; every
# formal release up to 2026.6.5 has an earlier label and holds m3.
_WATER_USE_DEPTH_SCHEMA = "2026.6.dev2"
WATER_USE_MIGRATION_MESSAGE = (
    "This configuration uses observed water use, and its forcing gives Wuh in m3, "
    "as SUEWS releases up to 2026.6.5 read it. Wuh is now a depth in mm, so the "
    "configuration must be converted together with its forcing. Use 'suews convert "
    "-i <old configuration> -o new/config.yml --forcing forcing.txt --forcing-output "
    "new/forcing.txt --manifest new/conversion.json'. If the forcing already gives Wuh "
    "in mm, select modelled water use in the old configuration, convert it, then select "
    "observed water use in the new one."
)
WATER_USE_UNCERTAIN_UNIT_MESSAGE = (
    "[yaml-upgrade] WARNING: the configuration uses observed water use and has schema "
    f"{_WATER_USE_DEPTH_SCHEMA}, a development version in which the unit of Wuh changed "
    "from m3 to mm. Wuh is taken as mm. If the forcing gives m3, convert the "
    "configuration again with its forcing: add -f 2026.6.5 and --forcing."
)
SOIL_EVIDENCE_MESSAGE = (
    "Soil-moisture migration evidence is incomplete or inconsistent; run the "
    "coordinated converter (suews convert --forcing ...) instead of calling the "
    "schema handler directly"
)


@dataclass(frozen=True)
class SoilMigrationContext:
    """Explicit evidence supplied by the coordinated forcing converter.

    Bounds are indexed by site position and expressed in metres. The completed
    manifest records original_method, source_unit, input_sha256 and output_sha256.
    This context is never serialised as runtime configuration.
    """

    layer_bounds: dict[int, tuple[float, float]]
    original_method: int
    forcing_manifest: dict
    legacy_depth_is_thickness: bool = False
    # Decisions taken by the handler, copied into the manifest ``changes``.
    notes: list = field(default_factory=list)


def observes_water_use(document: Mapping) -> bool:
    """Return whether a configuration of any release selects observed water use."""
    from ...data_model.validation.rules.hard_invariants import (  # ruff: ignore[import-outside-top-level]
        resolve_water_use_code,
    )

    model = document.get("model")
    physics = model.get("physics") if isinstance(model, Mapping) else None
    if not isinstance(physics, Mapping):
        return False
    given = [
        physics[key]
        for key in ledger.spellings_of("ModelPhysics", "water_use")
        if key in physics
    ]
    # Older releases read ``true`` as method 1.
    return any(resolve_water_use_code(v) == 1 or _soil_raw(v) is True for v in given)


def reads_water_use_volume(from_schema: str) -> bool:
    """Return whether forcing of this source schema gives ``Wuh`` in m3."""
    return _schema_sort_key(from_schema) < _schema_sort_key(_WATER_USE_DEPTH_SCHEMA)


def _check_water_use_unit(document, from_schema, to_schema, *, converted) -> None:
    """Refuse a configuration whose observed water use would silently change unit."""
    if reads_water_use_volume(to_schema) or not observes_water_use(document):
        return
    if reads_water_use_volume(from_schema):
        if not converted:
            raise YamlUpgradeError(WATER_USE_MIGRATION_MESSAGE)
    elif from_schema == _WATER_USE_DEPTH_SCHEMA != to_schema:
        # Collected too, so the manifest of a paired conversion records it.
        _advise_profile_rewrite(WATER_USE_UNCERTAIN_UNIT_MESSAGE)


def _soil_raw(value):
    if isinstance(value, dict) and "value" in value:
        return _soil_raw(value["value"])
    if hasattr(value, "value"):
        return _soil_raw(value.value)
    return value


def _soil_method(value):
    raw = _soil_raw(value)
    if isinstance(raw, str):
        raw = raw.strip().lower().rsplit(".", 1)[-1]
        raw = {"modelled": 0, "observed_volumetric": 1,
               "observed_gravimetric": 2, "observed": "observed"}.get(raw, raw)
        if isinstance(raw, str) and raw in ("0", "1", "2"):
            raw = int(raw)
    if raw not in (0, 1, 2, "observed"):
        raise YamlUpgradeError(f"Unknown legacy soil-moisture method {raw!r}")
    return raw


def _scaled_soil_value(value, scale):
    try:
        scaled = float(_soil_raw(value)) * scale
    except OverflowError as exc:
        raise YamlUpgradeError("Soil observation exceeds the range for unit conversion.") from exc
    if isinstance(value, dict):
        result = _detached(value)
        result["value"] = scaled
        return result
    return scaled


def _soil_migration_physics(document: dict) -> dict:
    """Validate the containers read by the soil migration before changing them."""
    model = document.get("model", {})
    if not isinstance(model, dict):
        raise YamlUpgradeError("model must be a mapping")
    physics = model.get("physics", {})
    if not isinstance(physics, dict):
        raise YamlUpgradeError("model.physics must be a mapping")
    sites = document.get("sites", [])
    if not isinstance(sites, list):
        raise YamlUpgradeError("sites must be a list for soil migration")
    for index, site in enumerate(sites):
        if not isinstance(site, dict):
            raise YamlUpgradeError(f"sites[{index}] must be a mapping")
        props = site.get("properties", {})
        if not isinstance(props, dict):
            raise YamlUpgradeError(f"sites[{index}].properties must be a mapping")
        sensor = props.get("soil_observation")
        if sensor is not None and not isinstance(sensor, dict):
            raise YamlUpgradeError(f"sites[{index}].properties.soil_observation must be a mapping")
    return physics


def _migrate_2026_6_dev8_to_2026_6_dev9(cfg: dict, *, migration_context=None) -> dict:
    """Apply the soil delta transactionally, retaining original method evidence."""
    result = _detached(cfg)
    physics = _soil_migration_physics(result)
    aliases = ledger.spellings_of("ModelPhysics", "soil_moisture")
    present = [key for key in aliases if key in physics]
    if len(present) > 1:
        raise YamlUpgradeError("Both legacy and canonical soil-moisture inputs were supplied; select one contract before conversion.")
    key = present[0] if present else None
    method = _soil_method(physics[key]) if key else 0
    active = method != 0
    context = migration_context
    sites = result.get("sites", [])
    if active:
        if not isinstance(context, SoilMigrationContext):
            raise YamlUpgradeError(SOIL_MIGRATION_MESSAGE)
        manifest = context.forcing_manifest
        expected_unit = {1: "m3 m-3", 2: "kg kg-1"}.get(context.original_method)
        if (expected_unit is None or (method != "observed" and method != context.original_method)
                or manifest.get("completed") is not True
                or manifest.get("original_method") != context.original_method
                or manifest.get("source_unit") != expected_unit
                or any(not isinstance(manifest.get(k), str) or len(manifest[k]) != 64
                       or any(c not in "0123456789abcdef" for c in manifest[k])
                       for k in ("input_sha256", "output_sha256"))
                or any(i not in context.layer_bounds for i in range(len(sites)))):
            raise YamlUpgradeError(SOIL_EVIDENCE_MESSAGE)
    logs = []
    for i, site in enumerate(sites):
        props = site.get("properties", {})
        old = props.get("soil_observation")
        if not active:
            if old is not None and any(
                k in old for k in ledger.legacy_soil_observation_keys()
            ):
                if "smcap" in old:
                    logs.append("Sensor saturation capacity is retired; deficit now uses the configured model soil-store capacity")
                props.pop("soil_observation")
                logs.append(f"sites[{i}].soil_observation removed: inactive legacy sensor metadata cannot establish represented layer bounds")
            continue
        old = old or {}
        if any(k in old for k in ("layer_depth", "layer_top")):
            raise YamlUpgradeError("Both legacy and canonical soil-moisture inputs were supplied; select one contract before conversion.")
        top, depth = context.layer_bounds[i]
        try:
            finite_bounds = math.isfinite(top) and math.isfinite(depth)
        except OverflowError as exc:
            raise YamlUpgradeError(f"sites[{i}]: soil layer bounds exceed the numeric range.") from exc
        if not finite_bounds or abs(top) > 1e-6 or depth <= 0:
            raise YamlUpgradeError(
                "Observed soil moisture represents the whole soil store: pass "
                f"--layer-top 0 and a finite positive --layer-depth in m (got --layer-top {top:g}, "
                f"--layer-depth {depth:g})"
            )
        new = {"layer_top": top, "layer_depth": depth}
        if "depth" in old:
            new["layer_depth"] = _scaled_soil_value(
                old[ledger.bridge_columns("SoilObservationConfig")["layer_depth"]], 0.001
            )
            legacy_depth = float(_soil_raw(new["layer_depth"]))
            if context.legacy_depth_is_thickness and not math.isclose(legacy_depth, depth, rel_tol=0, abs_tol=1e-6):
                raise YamlUpgradeError(
                    f"sites[{i}]: legacy soil_observation depth {legacy_depth:g} m "
                    f"({float(_soil_raw(old['depth'])):g} mm) disagrees with --layer-depth {depth:g} m. "
                    "--legacy-depth-is-thickness requires them to match: pass "
                    f"--layer-depth {legacy_depth:g}, or drop --legacy-depth-is-thickness "
                    "to treat the legacy depth as the sensor installation depth"
                )
            if context.legacy_depth_is_thickness:
                note = f"sites[{i}].depth -> layer_depth: confirmed thickness, mm to m, scale 0.001"
            else:
                if isinstance(new["layer_depth"], dict):
                    new["layer_depth"]["value"] = depth
                else:
                    new["layer_depth"] = depth
                note = (
                    f"sites[{i}].depth {legacy_depth:g} m (legacy {float(_soil_raw(old['depth'])):g} mm) "
                    f"discarded as installation depth; layer_depth {depth:g} m from --layer-depth"
                )
            logs.append(note)
            context.notes.append(note)
        for name in ("ref", "soil_not_rocks"):
            if name in old:
                new[name] = old[name]
        if "bulk_density" in old:
            new["bulk_density"] = _scaled_soil_value(old["bulk_density"], 1000)
            logs.append(f"sites[{i}].bulk_density: g cm-3 to kg m-3, scale 1000")
        if "smcap" in old:
            logs.append("Sensor saturation capacity is retired; deficit now uses the configured model soil-store capacity")
        unknown = set(old) - {"depth", "smcap", "bulk_density", "soil_not_rocks", "ref"}
        if unknown:
            raise YamlUpgradeError(f"Unrecognised legacy soil observation fields: {sorted(unknown)}")
        props["soil_observation"] = new
    if key:
        entry = physics.pop(key)
        if isinstance(entry, dict):
            entry["value"] = "observed" if active else "modelled"
        else:
            entry = "observed" if active else "modelled"
        physics["soil_moisture"] = entry
        logs.append(f"{key} -> soil_moisture; original method {method}")
    if active:
        # Validate all sites against the current schema using a throwaway copy
        # stripped of legacy radiation, continuation-state placeholders,
        # pre-dev16 non-finite sdd_id values, pre-dev17 non-integer DOYs,
        # pre-dev20 non-canonical 10-minute profile keys, 10-minute profile
        # alias names, pre-dev22 vertical optical keys, and pre-dev24
        # out-of-scale day/night profiles; the
        # returned dev9 mapping stays intact for later deltas and single-pass
        # logging.
        from ...data_model.core.config import SUEWSConfig
        candidate, _ = _drop_legacy_radiation_memory_zeros(result)
        candidate, _ = _drop_legacy_continuation_state_placeholders(candidate)
        _clear_nonfinite_sdd_for_dev9_candidate(candidate)
        _clear_noninteger_doy_for_dev9_candidate(candidate)
        _clear_noncanonical_ten_minute_keys_for_dev9_candidate(candidate)
        _canonicalise_ten_minute_profile_names_for_dev9_candidate(candidate)
        candidate = _clear_non_owning_vertical_layer_optical_keys_for_dev9_candidate(
            candidate
        )
        candidate = _clear_pre_dev24_day_night_profiles_for_dev9_candidate(candidate)
        # The later deltas have not run yet, so bring the throwaway copy the
        # rest of the way. Rename the field before its dev31 value change.
        # Only the real migration should log either change.
        with capture_upgrade_log():
            candidate = _migrate_2026_6_dev24_to_2026_6_dev25(candidate)
            _rename_roughness_sublayer_alias(candidate)
        # Removed in dev26 / dev28 / dev30; those steps drop (and log) them on the real
        # result, so only this throwaway candidate is cleaned silently here.
        _clear_narp_trans_site_for_candidate(candidate)
        _clear_stebbs_parameters_for_candidate(candidate)
        _clear_anohm_parameters_for_candidate(candidate)
        # Moved in dev32, after the dev30 drops; removed from dev38 to dev40.
        with capture_upgrade_log():
            _move_site_air_temperatures(candidate)
            for step in pairwise(_UNUSED_VALUE_VERSIONS):
                _drop_unused_values(candidate, *step)
        candidate["schema_version"] = CURRENT_SCHEMA_VERSION
        from pydantic import ValidationError

        try:
            SUEWSConfig.model_validate(candidate)
        except ValidationError:
            # The soil command words field errors for the user (as before).
            raise
        except ValueError as exc:
            raise YamlUpgradeError(
                "The converted configuration does not load under the current "
                f"schema, so no soil conversion was written: {exc}"
            ) from exc
        logs.append(f"legacy xsmd conversion confirmed; original method {context.original_method}; "
                    f"input_sha256={context.forcing_manifest['input_sha256']}; "
                    f"output_sha256={context.forcing_manifest['output_sha256']}")
    for message in logs:
        _log(f"[yaml-upgrade]   {message}")
    return result


def _migrate_2026_6_dev3_to_current(cfg: dict) -> dict:
    """Chain the optional STEBBS controls and all subsequent schema deltas."""
    cfg = _migrate_2026_6_dev3_to_2026_6_dev4(cfg)
    return _migrate_2026_6_dev4_to_current(cfg)


def _migrate_2026_6_dev2_to_current(cfg: dict) -> dict:
    """Apply the CO2Params renames and all subsequent schema deltas."""
    cfg = _migrate_2026_6_dev2_to_2026_6_dev3(cfg)
    return _migrate_2026_6_dev3_to_current(cfg)


def _migrate_2026_6_dev1_to_current(cfg: dict) -> dict:
    """Chain the dev2 identity delta and all subsequent schema deltas."""
    cfg = _migrate_2026_6_dev1_to_2026_6_dev2(cfg)
    return _migrate_2026_6_dev2_to_current(cfg)


def _migrate_2026_4_to_current(cfg: dict) -> dict:
    """Chain 2026.4 -> 2026.5 released schema -> current dev schema."""
    cfg = _migrate_2026_4_to_2026_5(cfg)
    return _migrate_2026_5_to_current(cfg)


def _migrate_2026_1_to_2026_4(cfg: dict) -> dict:
    """Pure #1240/#1242/#1261 delta, without the Category 1 renames."""
    cfg = _strip_internal_only_fields(cfg)
    any_profile_split = False
    for arch in _walk_site_container(cfg, "building_archetype"):
        if _split_profile_fields(arch):
            any_profile_split = True
    _apply_ledger_renames(cfg, "2026.1", "2026.4", _STEBBS)
    _apply_ledger_drops(cfg, "2026.1", "2026.4", _ARCH_AND_STEBBS)
    if any_profile_split:
        _select_scheduled_setpoint_method(cfg)
    return cfg


def _migrate_2025_11_to_2026_4(cfg: dict) -> dict:
    """Chain #879 clean-up -> 2026.1 delta, stopping at 2026.4."""
    cfg = _migrate_2025_11_to_2026_1(cfg)
    return _migrate_2026_1_to_2026_4(cfg)


def _migrate_2025_11_to_current(cfg: dict) -> dict:
    """Chain #879 clean-up -> 2026.1 delta -> 2026.5 -> current dev schema."""
    cfg = _migrate_2025_11_to_2026_4(cfg)
    return _migrate_2026_4_to_current(cfg)


def _migrate_2026_1_to_current(cfg: dict) -> dict:
    """Chain 2026.1 delta -> 2026.5 released schema -> current dev schema."""
    cfg = _migrate_2026_1_to_2026_4(cfg)
    return _migrate_2026_4_to_current(cfg)


def _migrate_2026_6_dev9_to_2026_6_dev10(cfg: dict) -> dict:
    """Stamp the corrected storage-capacity semantics without rewriting user inputs."""
    return cfg


_SOIL_PARAMS_REQUIRED_DEV11: tuple[tuple[str, str], ...] = tuple(
    (name, ledger.bridge_columns("SurfaceProperties").get(name, name))
    for name in (
        "soil_depth",
        "soil_store_capacity",
        "saturated_hydraulic_conductivity",
    )
)


def _format_site_label(site_idx: int, site: dict) -> str:
    """Return a concise site identifier naming index, name and gridiv."""
    parts: list[str] = []
    raw_name = _unwrap_scalar(site.get("name"))
    if raw_name is not None and str(raw_name).strip():
        parts.append(str(raw_name).strip())
    raw_gridiv = _unwrap_scalar(site.get("gridiv"))
    if raw_gridiv is not None and not isinstance(raw_gridiv, bool):
        parts.append(f"gridiv={raw_gridiv}")
    if parts:
        return f"sites[{site_idx}] ({', '.join(parts)})"
    return f"sites[{site_idx}]"


def _positive_soil_capacity(surface: dict) -> float | None:
    """Return a finite or infinite positive soil store capacity, or None."""
    for name in ledger.known_spellings(
        "SurfaceProperties", "soil_store_capacity", own_only=True
    ):
        if name not in surface:
            continue
        raw = _unwrap_scalar(surface.get(name))
        if raw is None or isinstance(raw, bool):
            continue
        value = _as_numeric_float(raw)
        if value is None:
            return None
        if not math.isnan(value) and value > 0.0:
            return value
        return None
    return None


def _active_surface_sfr(surface: dict) -> float | None:
    """Return finite positive surface fraction for *surface*, or None when inactive.

    An omitted fraction counts as 1/7, which the model used before 2026.6.dev35.
    """
    raw_sfr = (
        _unwrap_scalar(surface.get("sfr")) if "sfr" in surface else (1.0 / 7.0)
    )
    sfr_value = _as_numeric_float(raw_sfr)
    if sfr_value is None or not (math.isfinite(sfr_value) and sfr_value > 0.0):
        return None
    return sfr_value


def _set_zero_soil_param(surface: dict, canonical: str, legacy: str) -> None:
    """Write explicit 0.0 for a missing/null soil field, preserving ref metadata."""
    if canonical in surface and isinstance(surface[canonical], dict):
        surface[canonical]["value"] = 0.0
        surface.pop(legacy, None)
    elif legacy in surface and isinstance(surface[legacy], dict):
        entry = surface.pop(legacy)
        entry["value"] = 0.0
        surface[canonical] = entry
    else:
        surface.pop(legacy, None)
        surface[canonical] = {"value": 0.0}


def _as_numeric_float(raw: object) -> float | None:
    """Convert non-bool numeric *raw* to float, returning None otherwise."""
    if raw is None or isinstance(raw, bool):
        return None
    try:
        return float(raw)
    except (TypeError, ValueError, OverflowError):
        return None


def _zero_soil_depth_reason(
    site_label: str,
    surface_name: str,
    surface: dict,
    sfr_value: float,
    positive_cap: float,
) -> str | None:
    """Return an error reason when *surface* supplies explicit zero ``soil_depth``."""
    for name in ledger.known_spellings("SurfaceProperties", "soil_depth", own_only=True):
        if name not in surface:
            continue
        raw = _unwrap_scalar(surface.get(name))
        if raw is None:
            continue
        depth_value = _as_numeric_float(raw)
        if depth_value is not None and depth_value == 0:
            return (
                f"{site_label} properties.land_cover.{surface_name}.soil_depth "
                f"is 0 (sfr={sfr_value:g}, soil_store_capacity={positive_cap:g})"
            )
        return None
    return None


def validate_active_soil_depth_raw(cfg: dict) -> None:
    """Reject explicit zero ``soil_depth`` on active positive-capacity surfaces.

    Checks canonical (``soil_depth``, ``soil_store_capacity``) and legacy
    (``soildepth``, ``soilstorecap``) keys across all six non-water surfaces
    without mutating *cfg*. Raises :class:`YamlUpgradeError` before any output
    file is written.
    """
    zero_depths: list[str] = []
    for site_idx, site in enumerate(cfg.get("sites", []) or []):
        if not isinstance(site, dict):
            continue
        props = site.get("properties")
        land_cover = props.get("land_cover") if isinstance(props, dict) else None
        if not isinstance(land_cover, dict):
            continue
        site_label = _format_site_label(site_idx, site)
        for surface_name in NON_WATER_SURFACES:
            surface = land_cover.get(surface_name)
            # A missing area is asked for by the validator, not judged here.
            if not isinstance(surface, dict) or "sfr" not in surface:
                continue
            sfr_value = _active_surface_sfr(surface)
            if sfr_value is None:
                continue
            positive_cap = _positive_soil_capacity(surface)
            if positive_cap is None:
                continue
            reason = _zero_soil_depth_reason(
                site_label, surface_name, surface, sfr_value, positive_cap
            )
            if reason is not None:
                zero_depths.append(reason)
    if zero_depths:
        raise YamlUpgradeError(
            "Cannot migrate configuration: "
            + "; ".join(zero_depths)
            + ". Active non-water surfaces with positive soil_store_capacity "
            "require a positive soil_depth (in mm); zero soil_depth breaks "
            "wet-day soil water balance."
        )


def _migrate_active_surface_soil_params(
    site_label: str,
    surface_name: str,
    surface: dict,
    invalid_depths: list[str],
    pending_logs: list[str],
) -> None:
    """Apply dev11 soil parameter migration to one non-water surface mapping."""
    sfr_value = _active_surface_sfr(surface)
    if sfr_value is None:
        return
    positive_cap = _positive_soil_capacity(surface)
    for canonical, legacy in _SOIL_PARAMS_REQUIRED_DEV11:
        if any(
            _unwrap_scalar(surface.get(name)) is not None
            for name in (canonical, legacy)
        ):
            if canonical == "soil_depth" and positive_cap is not None:
                reason = _zero_soil_depth_reason(
                    site_label, surface_name, surface, sfr_value, positive_cap
                )
                if reason is not None:
                    invalid_depths.append(reason)
            continue
        if canonical == "soil_depth" and positive_cap is not None:
            invalid_depths.append(
                f"{site_label} properties.land_cover.{surface_name}.soil_depth "
                "is missing or null "
                f"(sfr={sfr_value:g}, soil_store_capacity={positive_cap:g})"
            )
            continue
        _set_zero_soil_param(surface, canonical, legacy)
        pending_logs.append(
            f"[yaml-upgrade]   set '{site_label} land_cover.{surface_name}.{canonical}' "
            "to 0.0 (absent or null on active surface; the value the model used)"
        )


def _migrate_2026_6_dev10_to_2026_6_dev11(cfg: dict) -> dict:
    """Migrate active non-water surface soil parameters to schema 2026.6.dev11.

    From 2026.6.dev11, ``soil_depth``, ``soil_store_capacity`` and
    ``saturated_hydraulic_conductivity`` are required on every active
    (``sfr > 0``) non-water surface (#2077, #2001). When ``soil_depth`` is
    missing, null, or explicitly ``0`` on an active surface with positive
    ``soil_store_capacity``, migration refuses to proceed (zero ``soil_depth``
    divides by zero in horizontal soil water redistribution and breaks wet-day
    water balance) and raises ``YamlUpgradeError`` listing every affected site
    and surface so the user can supply a positive ``soil_depth`` explicitly.
    Supplied positive values, inactive (``sfr == 0``) surfaces and ``water``
    remain unchanged; other missing or null soil parameters (including
    ``soil_depth`` when soil store capacity is zero or absent) receive explicit
    ``0.0`` while preserving any reference metadata.
    """
    result = _detached(cfg)
    invalid_depths: list[str] = []
    pending_logs: list[str] = []
    for site_idx, site in enumerate(result.get("sites", []) or []):
        if not isinstance(site, dict):
            continue
        props = site.get("properties")
        land_cover = props.get("land_cover") if isinstance(props, dict) else None
        if not isinstance(land_cover, dict):
            continue
        site_label = _format_site_label(site_idx, site)
        for surface_name in NON_WATER_SURFACES:
            surface = land_cover.get(surface_name)
            if isinstance(surface, dict):
                _migrate_active_surface_soil_params(
                    site_label, surface_name, surface, invalid_depths, pending_logs
                )
    if invalid_depths:
        raise YamlUpgradeError(
            "Cannot migrate configuration to schema 2026.6.dev11: "
            + "; ".join(invalid_depths)
            + ". Active non-water surfaces with positive soil_store_capacity "
            "require a positive user-supplied soil_depth (in mm) before "
            "migration; zero soil_depth breaks wet-day soil water balance."
        )
    for message in pending_logs:
        _log(message)
    return result


def _migrate_2026_6_dev11_to_2026_6_dev12(cfg: dict) -> dict:
    """Remove explicit numeric zeros from inapplicable water destinations.

    Validate only the fields this delta owns, through the public parser and
    destination validator. Partial configurations need not supply routing
    fractions, and applicable destinations retain their original representation.
    Nulls and accepted non-numeric representations remain unchanged.
    """
    from ...data_model.core.hydro import WaterDistribution
    from ...data_model.core.type import SurfaceType

    result = _detached(cfg)
    pending_logs: list[str] = []
    for site_idx, site in enumerate(result.get("sites", []) or []):
        if not isinstance(site, dict):
            continue
        props = site.get("properties")
        land_cover = props.get("land_cover") if isinstance(props, dict) else None
        if not isinstance(land_cover, dict):
            continue
        for surface_name in NON_WATER_SURFACES:
            surface = land_cover.get(surface_name)
            dist = surface.get("waterdist") if isinstance(surface, dict) else None
            if not isinstance(dist, dict):
                continue
            required = WATER_DISTRIBUTION_REQUIRED[surface_name]
            for name in WaterDistribution.model_fields:
                if not name.startswith("to_") or name in required or name not in dist:
                    continue
                path = (
                    f"{_format_site_label(site_idx, site)} "
                    f"properties.land_cover.{surface_name}.waterdist.{name}"
                )
                try:
                    parsed = WaterDistribution.model_validate({name: dist[name]})
                    parsed.validate_distribution(
                        SurfaceType(surface_name),
                        require_complete=False,
                        normalise_zero_disallowed=True,
                    )
                except ValueError as exc:
                    raise YamlUpgradeError(
                        f"Cannot migrate configuration to schema 2026.6.dev12: "
                        f"{path}: {exc}"
                    ) from exc
                raw = _unwrap_scalar(dist[name])
                if isinstance(raw, numbers.Real) and not isinstance(raw, bool) and raw == 0:
                    del dist[name]
                    pending_logs.append(
                        f"[yaml-upgrade]   drop '{path}' "
                        "(explicit numeric zero in an inapplicable destination; "
                        "absence preserves the load-time routing)"
                    )
    for message in pending_logs:
        _log(message)
    return result


_HANDLERS: dict[tuple[str, str], Handler] = {
    # Identity at the current schema is explicit so the dispatch completes
    # even when no real upgrade is needed.
    (CURRENT_SCHEMA_VERSION, CURRENT_SCHEMA_VERSION): _identity,
    # Intermediate stops at 2026.4 (used by callers pinning an older
    # target, e.g. migrate(..., to_version="2026.4")).
    ("2026.1", "2026.4"): _migrate_2026_1_to_2026_4,
    ("2025.11", "2026.4"): _migrate_2025_11_to_2026_4,
    # Upgrade each prior released schema straight to the current 2026.5
    # schema. 2026.5 is the collapse of the 2026.5.dev1..dev14 development
    # cycle into a single released label (see SCHEMA_VERSIONS["2026.5"] and
    # `.claude/rules/python/schema-versioning.md`). The (2026.4 -> 2026.5)
    # handler therefore applies the whole union of dev-cycle deltas in
    # order: #1256 Category 1 snake_case sweep, #1327 STEBBS ext->External,
    # #1321 ModelPhysics suffix drop, #1334 + #1337 STEBBS/Snow snake_case
    # and hot-water prefix unification, #972 accept-only nested physics,
    # #1333 completeness-validator tightening, the naming-convention Rule 2
    # reorders (#1395 / gh#1392 / gh#1394), #1372 model.control restructure
    # (+#1420 forcing-adapter follow-up), gh#1452 Column D alignment,
    # gh#1456 STEBBS physics fold, and gh#1495 frontal_area_index selector.
    # _migrate_2026_4_to_current chains _migrate_2026_4_to_2026_5 (Category 1)
    # then _migrate_2026_5_to_current (the remaining dev-cycle union).
    ("2026.6.dev7", CURRENT_SCHEMA_VERSION): _migrate_2026_6_dev7_to_2026_6_dev8,
    ("2026.6.dev6", CURRENT_SCHEMA_VERSION): _migrate_2026_6_dev6_to_current,
    ("2026.6.dev5", CURRENT_SCHEMA_VERSION): _migrate_2026_6_dev5_to_current,
    ("2026.6.dev4", CURRENT_SCHEMA_VERSION): _migrate_2026_6_dev4_to_current,
    ("2026.6.dev3", CURRENT_SCHEMA_VERSION): _migrate_2026_6_dev3_to_current,
    ("2026.6.dev2", CURRENT_SCHEMA_VERSION): _migrate_2026_6_dev2_to_current,
    ("2026.6.dev1", CURRENT_SCHEMA_VERSION): _migrate_2026_6_dev1_to_current,
    ("2026.5", CURRENT_SCHEMA_VERSION): _migrate_2026_5_to_current,
    ("2026.4", CURRENT_SCHEMA_VERSION): _migrate_2026_4_to_current,
    ("2026.1", CURRENT_SCHEMA_VERSION): _migrate_2026_1_to_current,
    ("2025.11", CURRENT_SCHEMA_VERSION): _migrate_2025_11_to_current,
}


# Snapshot the outgoing routes before wrapping; intermediate dev8 targets keep
# their original bodies. Every older-to-current edge composes the delta once.
def _with_soil_delta(handler):
    @wraps(handler)
    def migrate(cfg, *, migration_context=None):
        cfg = handler(_detached(cfg))
        return _migrate_2026_6_dev8_to_2026_6_dev9(cfg, migration_context=migration_context)
    return migrate


for (_source, _target), _handler in list(_HANDLERS.items()):
    if _target == CURRENT_SCHEMA_VERSION and _source != CURRENT_SCHEMA_VERSION:
        _HANDLERS[(_source, "2026.6.dev8")] = _handler
        _HANDLERS[(_source, _target)] = _with_soil_delta(_handler)
_HANDLERS[("2026.6.dev8", CURRENT_SCHEMA_VERSION)] = _migrate_2026_6_dev8_to_2026_6_dev9

# dev10 changes how the model reads the same inputs. The existing routes
# to current therefore also produce valid dev9 content for callers pinning dev9.
for (_source, _target), _handler in list(_HANDLERS.items()):
    if _target == CURRENT_SCHEMA_VERSION and _source != CURRENT_SCHEMA_VERSION:
        _HANDLERS[(_source, "2026.6.dev9")] = _handler
_HANDLERS[("2026.6.dev9", CURRENT_SCHEMA_VERSION)] = _migrate_2026_6_dev9_to_2026_6_dev10


def apply_migration_handler(handler, cfg, *, migration_context=None):
    """Pass private context only to handlers declaring that keyword."""
    from inspect import signature
    if "migration_context" in signature(handler, follow_wrapped=False).parameters:
        return handler(cfg, migration_context=migration_context)
    return handler(cfg)


# dev11 requires soil_depth, soil_store_capacity and
# saturated_hydraulic_conductivity on active non-water surfaces. Existing
# routes keep targeting dev10 for callers pinning dev10, and compose the dev11
# delta when upgrading to the current schema.
def _with_soil_params_delta(handler):
    @wraps(handler)
    def migrate(cfg, *, migration_context=None):
        cfg = apply_migration_handler(
            handler, _detached(cfg), migration_context=migration_context
        )
        return _migrate_2026_6_dev10_to_2026_6_dev11(cfg)
    return migrate


for (_source, _target), _handler in list(_HANDLERS.items()):
    if _target == CURRENT_SCHEMA_VERSION and _source != CURRENT_SCHEMA_VERSION:
        _HANDLERS[(_source, "2026.6.dev10")] = _handler
        _HANDLERS[(_source, _target)] = _with_soil_params_delta(_handler)
_HANDLERS[("2026.6.dev10", CURRENT_SCHEMA_VERSION)] = _migrate_2026_6_dev10_to_2026_6_dev11


# Preserve every dev11 target, including private soil migration context, before
# composing the water-distribution delta onto current-target routes.
def _with_water_distribution_delta(handler):
    @wraps(handler)
    def migrate(cfg, *, migration_context=None):
        cfg = apply_migration_handler(
            handler, _detached(cfg), migration_context=migration_context
        )
        return _migrate_2026_6_dev11_to_2026_6_dev12(cfg)
    return migrate


for (_source, _target), _handler in list(_HANDLERS.items()):
    if _target == CURRENT_SCHEMA_VERSION and _source != CURRENT_SCHEMA_VERSION:
        _HANDLERS[(_source, "2026.6.dev11")] = _handler
        _HANDLERS[(_source, _target)] = _with_water_distribution_delta(_handler)
_HANDLERS[("2026.6.dev11", CURRENT_SCHEMA_VERSION)] = _migrate_2026_6_dev11_to_2026_6_dev12


def _drop_legacy_radiation_memory_zeros(cfg: dict) -> tuple[dict, list[str]]:
    """Drop legacy seven-zero radiation placeholders without mutating ``cfg``.

    Returns the copied mapping and pending log messages; refuses non-zero
    values with ``YamlUpgradeError`` so restart memory is never discarded.
    """
    cfg = _detached(cfg)
    pending_logs: list[str] = []
    sites = cfg.get("sites")
    if not isinstance(sites, list):
        return cfg, pending_logs
    for index, site in enumerate(sites):
        states = site.get("initial_states") if isinstance(site, dict) else None
        if not isinstance(states, dict):
            continue
        for name in ("qn_surfs", "dqndt_surf"):
            if name not in states:
                continue
            values = states[name]
            path = f"sites[{index}].initial_states.{name}"
            if not (
                isinstance(values, list) and len(values) == 7
                and all(isinstance(v, numbers.Real) and not isinstance(v, bool)
                        and v == 0 for v in values)
            ):
                raise YamlUpgradeError(
                    f"{path} cannot initialise radiation memory for a fresh run. "
                    "Only legacy seven-zero placeholders can be migrated. "
                    "Remove the field to cold-start, or use a complete checkpoint "
                    "for continuation."
                )
            del states[name]
            pending_logs.append(
                f"[yaml-upgrade] dropped {path}: legacy zero placeholder; "
                "radiation memory is formed internally during cold start"
            )
    return cfg, pending_logs


def _migrate_2026_6_dev12_to_2026_6_dev13(cfg: dict) -> dict:
    """Remove old generated zeros without silently discarding restart values."""
    cfg, pending_logs = _drop_legacy_radiation_memory_zeros(cfg)
    for message in pending_logs:
        _log(message)
    return cfg


def _with_radiation_memory_delta(handler):
    @wraps(handler)
    def migrate(cfg, *, migration_context=None):
        cfg = apply_migration_handler(
            handler, _detached(cfg), migration_context=migration_context
        )
        return _migrate_2026_6_dev12_to_2026_6_dev13(cfg)
    return migrate


for (_source, _target), _handler in list(_HANDLERS.items()):
    if _target == CURRENT_SCHEMA_VERSION and _source != CURRENT_SCHEMA_VERSION:
        _HANDLERS[(_source, "2026.6.dev12")] = _handler
        _HANDLERS[(_source, _target)] = _with_radiation_memory_delta(_handler)
_HANDLERS[("2026.6.dev12", CURRENT_SCHEMA_VERSION)] = _migrate_2026_6_dev12_to_2026_6_dev13


def _is_bool_like(value: object) -> bool:
    """Return True for Python ``bool`` and NumPy ``bool_`` scalars."""
    return isinstance(value, bool) or type(value).__name__ == "bool_"


def _is_real_zero(value: object) -> bool:
    """Return True when ``value`` is a non-boolean real zero."""
    return isinstance(value, numbers.Real) and not _is_bool_like(value) and value == 0


def _is_real_equal(value: object, expected: float) -> bool:
    """Return True when ``value`` is a finite non-boolean real equal to ``expected``."""
    if not isinstance(value, numbers.Real) or _is_bool_like(value):
        return False
    try:
        numeric = float(value)
    except OverflowError:
        return False
    return math.isfinite(numeric) and numeric == expected


def _extract_control_tstep(cfg: dict) -> float | None:
    """Extract numeric ``model.control.tstep`` when present and finite."""
    model = cfg.get("model")
    control = model.get("control") if isinstance(model, dict) else None
    raw = control.get("tstep") if isinstance(control, dict) else None
    if isinstance(raw, dict):
        raw = raw.get("value")
    if isinstance(raw, numbers.Real) and not _is_bool_like(raw):
        try:
            numeric = float(raw)
        except OverflowError:
            return None
        if math.isfinite(numeric):
            return numeric
    return None


def _is_legacy_zero_wu(wu: object) -> bool:
    """Return True when ``wu`` is a legacy all-zero WaterUse placeholder mapping."""
    if not isinstance(wu, dict):
        return False
    allowed_keys = {"wu_total", "wu_auto", "wu_manual", "ref"}
    if not set(wu.keys()).issubset(allowed_keys):
        return False
    if wu.get("ref") is not None:
        return False
    for water_use_field in ("wu_total", "wu_auto", "wu_manual"):
        if water_use_field not in wu:
            continue
        entry = wu[water_use_field]
        if _is_real_zero(entry):
            continue
        if (
            isinstance(entry, dict)
            and set(entry.keys()).issubset({"value", "ref"})
            and "value" in entry
            and entry.get("ref") is None
            and _is_real_zero(entry["value"])
        ):
            continue
        return False
    return True


def _drop_legacy_continuation_state_placeholders(cfg: dict) -> tuple[dict, list[str]]:
    """Drop legacy continuation-state placeholders without mutating ``cfg``.

    Returns the copied mapping and pending log messages; refuses non-placeholder
    values with ``YamlUpgradeError`` so restart state is never silently dropped.
    """
    cfg = _detached(cfg)
    pending_logs: list[str] = []
    sites = cfg.get("sites")
    if not isinstance(sites, list):
        return cfg, pending_logs
    control_tstep = _extract_control_tstep(cfg)
    zero_only_fields = ("dt_since_start", "l_mod", "ustar", "ra_h", "rb", "rs")
    for index, site in enumerate(sites):
        states = site.get("initial_states") if isinstance(site, dict) else None
        if not isinstance(states, dict):
            continue
        for name in zero_only_fields:
            if name not in states:
                continue
            path = f"sites[{index}].initial_states.{name}"
            if not _is_real_zero(states[name]):
                raise YamlUpgradeError(
                    f"{path} cannot initialise continuation state for a fresh run. "
                    "Only legacy zero placeholders can be migrated. "
                    "Remove the field to cold-start, or use a complete checkpoint "
                    "for continuation."
                )
            del states[name]
            pending_logs.append(
                f"[yaml-upgrade] dropped {path}: legacy zero placeholder; "
                "continuation state is formed internally during cold start"
            )
        if "tair_av" in states:
            path = f"sites[{index}].initial_states.tair_av"
            val = states["tair_av"]
            if not (_is_real_zero(val) or _is_real_equal(val, C2K)):
                raise YamlUpgradeError(
                    f"{path} cannot initialise continuation state for a fresh run. "
                    "Only legacy cold-start placeholders (0 or 273.15) can be migrated. "
                    "Remove the field to cold-start, or use a complete checkpoint "
                    "for continuation."
                )
            del states["tair_av"]
            pending_logs.append(
                f"[yaml-upgrade] dropped {path}: legacy cold-start placeholder; "
                "tair_av is formed internally during cold start"
            )
        if "tstep_prev" in states:
            path = f"sites[{index}].initial_states.tstep_prev"
            val = states["tstep_prev"]
            allowed_tstep = control_tstep is not None and _is_real_equal(val, control_tstep)
            if not (_is_real_zero(val) or allowed_tstep):
                raise YamlUpgradeError(
                    f"{path} cannot initialise continuation state for a fresh run. "
                    "Only legacy cold-start placeholders (0 or model.control.tstep) "
                    "can be migrated. Remove the field to cold-start, or use a "
                    "complete checkpoint for continuation."
                )
            del states["tstep_prev"]
            pending_logs.append(
                f"[yaml-upgrade] dropped {path}: legacy cold-start placeholder; "
                "tstep_prev is seeded from model.control.tstep during cold start"
            )
        for veg in ("evetr", "dectr", "grass"):
            veg_state = states.get(veg)
            if not isinstance(veg_state, dict) or "wu" not in veg_state:
                continue
            path = f"sites[{index}].initial_states.{veg}.wu"
            if not _is_legacy_zero_wu(veg_state["wu"]):
                raise YamlUpgradeError(
                    f"{path} cannot initialise irrigation memory for a fresh run. "
                    "Only legacy zero placeholders can be migrated. "
                    "Remove the field to cold-start, or use a complete checkpoint "
                    "for continuation."
                )
            del veg_state["wu"]
            pending_logs.append(
                f"[yaml-upgrade] dropped {path}: legacy zero placeholder; "
                "irrigation memory is formed internally during cold start"
            )
    return cfg, pending_logs


def _migrate_2026_6_dev13_to_2026_6_dev14(cfg: dict) -> dict:
    """Remove legacy continuation-state placeholders without discarding restart values."""
    cfg, pending_logs = _drop_legacy_continuation_state_placeholders(cfg)
    for message in pending_logs:
        _log(message)
    return cfg


def _with_continuation_state_delta(handler):
    @wraps(handler)
    def migrate(cfg, *, migration_context=None):
        cfg = apply_migration_handler(
            handler, _detached(cfg), migration_context=migration_context
        )
        return _migrate_2026_6_dev13_to_2026_6_dev14(cfg)
    return migrate


for (_source, _target), _handler in list(_HANDLERS.items()):
    if _target == CURRENT_SCHEMA_VERSION and _source != CURRENT_SCHEMA_VERSION:
        _HANDLERS[(_source, "2026.6.dev13")] = _handler
        _HANDLERS[(_source, _target)] = _with_continuation_state_delta(_handler)
_HANDLERS[("2026.6.dev13", CURRENT_SCHEMA_VERSION)] = _migrate_2026_6_dev13_to_2026_6_dev14


def _migrate_2026_6_dev14_to_2026_6_dev15(cfg: dict) -> dict:
    """Preserve supplied drainage coefficients; never infer them from omission."""
    result = _detached(cfg)
    sites = result.get("sites")
    if not isinstance(sites, list):
        return result
    missing = []
    for i, site in enumerate(sites):
        if not isinstance(site, dict):
            continue
        props = site.get("properties")
        land_cover = props.get("land_cover") if isinstance(props, dict) else None
        if not isinstance(land_cover, dict):
            continue
        for name in NON_WATER_SURFACES:
            surface = land_cover.get(name)
            if not isinstance(surface, dict) or _active_surface_sfr(surface) is None:
                continue
            params = next(
                (
                    surface[key]
                    for key in ledger.spellings_of(
                        "SurfaceProperties", "storage_drain_params"
                    )
                    if key in surface
                ),
                None,
            )
            if params is None:
                # Migration also serves partial configuration/annotation work.
                # Preserve omission; engine validation requires the block later.
                continue
            if (
                not isinstance(params, dict)
                or _unwrap_scalar(params.get("drain_eq")) not in (1, 2, 3)
            ):
                continue
            for coef in ("drain_coef_1", "drain_coef_2"):
                if _unwrap_scalar(params.get(coef)) is None:
                    missing.append(
                        f"sites[{i}].properties.land_cover.{name}.storage_drain_params.{coef}"
                    )
    if missing:
        raise YamlUpgradeError(
            "Cannot migrate drainage coefficients to schema 2026.6.dev15: "
            + "; ".join(missing)
            + ". Supply the missing drainage block or coefficients before migration. "
            "Explicit zero is allowed; omission does not establish a zero coefficient."
        )
    return result


def _with_drainage_delta(handler):
    @wraps(handler)
    def migrate(cfg, *, migration_context=None):
        cfg = apply_migration_handler(
            handler, _detached(cfg), migration_context=migration_context
        )
        return _migrate_2026_6_dev14_to_2026_6_dev15(cfg)
    return migrate


for (_source, _target), _handler in list(_HANDLERS.items()):
    if _target == CURRENT_SCHEMA_VERSION and _source != CURRENT_SCHEMA_VERSION:
        _HANDLERS[(_source, "2026.6.dev14")] = _handler
        _HANDLERS[(_source, _target)] = _with_drainage_delta(_handler)
_HANDLERS[("2026.6.dev14", CURRENT_SCHEMA_VERSION)] = _migrate_2026_6_dev14_to_2026_6_dev15


def _clear_nonfinite_sdd_for_dev9_candidate(candidate: dict) -> None:
    """Keep pre-dev16 SDD representations out of the throwaway dev9 validation copy."""
    sites = candidate.get("sites")
    if not isinstance(sites, list):
        return
    for site in sites:
        states = site.get("initial_states") if isinstance(site, dict) else None
        if not isinstance(states, dict):
            continue
        for veg in ("evetr", "dectr", "grass"):
            surface = states.get(veg)
            if not isinstance(surface, dict) or "sdd_id" not in surface:
                continue
            raw = _unwrap_scalar(surface["sdd_id"])
            if type(raw).__module__ == "numpy" and hasattr(raw, "item"):
                raw = raw.item()
            if isinstance(raw, bool):
                surface.pop("sdd_id")
                continue
            if isinstance(raw, numbers.Real) or type(raw).__module__ == "numpy":
                with suppress(TypeError, ValueError, OverflowError):
                    if not math.isfinite(float(raw)):
                        surface.pop("sdd_id")
                continue
            if isinstance(raw, str):
                with suppress(ValueError):
                    if not math.isfinite(float(raw)):
                        surface.pop("sdd_id")


def _max_dls_doy_for_config(cfg: dict) -> int:
    """Return 365 for non-leap-year start_time and 366 for leap or unknown years.

    Mirrors the validator rule ``geographic``.
    """
    model = cfg.get("model")
    control = model.get("control") if isinstance(model, dict) else None
    start_time = (
        _unwrap_scalar(control.get("start_time")) if isinstance(control, dict) else None
    )
    if start_time is not None:
        with suppress(ValueError, TypeError):
            year = int(str(start_time)[:4])
            if not calendar.isleap(year):
                return 365
    return 366


def _clear_noninteger_doy_for_dev9_candidate(candidate: dict) -> None:
    """Replace pre-dev17 valid DOY values on a throwaway dev9 validation copy.

    The dev8 -> dev9 observed-soil migration validates a throwaway copy with the
    current ``SUEWSConfig`` model, which enforces dev17 integer-only DOY rules.
    Historical targets ``dev9``..``dev16`` still accepted ``float`` DOYs (with
    ``ge=1, le=366`` already enforced on ``startdls``/``enddls`` and no bounds
    on ``ie_start``/``ie_end``). Replace only values that were historically
    valid before dev17 on that throwaway copy with ``1`` (preserving pair
    invariants) so historical targets keep pre-dev17 behaviour without relaxing
    pre-existing DLS bounds or mutating the returned config.
    """
    sites = candidate.get("sites")
    if not isinstance(sites, list):
        return
    max_dls_doy = float(_max_dls_doy_for_config(candidate))
    doy_specs = (
        ("irrigation", "ie_start", False),
        ("irrigation", "ie_end", False),
        ("anthropogenic_emissions", "startdls", True),
        ("anthropogenic_emissions", "enddls", True),
    )
    for site in sites:
        props = site.get("properties") if isinstance(site, dict) else None
        if not isinstance(props, dict):
            continue
        for section_name, field_name, has_pre_dev17_bounds in doy_specs:
            section = props.get(section_name)
            if not isinstance(section, dict) or field_name not in section:
                continue
            entry = section[field_name]
            if isinstance(entry, dict) and not (set(entry.keys()) <= {"value", "ref"}):
                continue
            raw = _unwrap_scalar(entry)
            if type(raw).__module__ == "numpy" and hasattr(raw, "item"):
                raw = raw.item()
            if isinstance(raw, bool):
                # Pre-dev17 float fields accepted True (1.0) on both irrigation
                # and DLS, and False (0.0) only on unbounded irrigation fields.
                if not has_pre_dev17_bounds or raw is True:
                    section[field_name] = 1
                continue
            if isinstance(raw, numbers.Real) or type(raw).__module__ == "numpy":
                with suppress(TypeError, ValueError, OverflowError):
                    fval = float(raw)
                    if has_pre_dev17_bounds:
                        if math.isfinite(fval) and 1.0 <= fval <= max_dls_doy and not fval.is_integer():
                            section[field_name] = 1
                    elif (
                        not math.isfinite(fval)
                        or not fval.is_integer()
                        or not (1 <= int(fval) <= 366)
                    ):
                        section[field_name] = 1
                continue
            if isinstance(raw, str):
                with suppress(ValueError):
                    fval = float(raw)
                    if not has_pre_dev17_bounds or (
                        math.isfinite(fval) and 1.0 <= fval <= max_dls_doy
                    ):
                        section[field_name] = 1


def validate_vegetation_sdd_raw(cfg: dict) -> None:
    """Report every explicitly invalid vegetation SDD without changing its source."""
    sites = cfg.get("sites")
    if not isinstance(sites, list):
        return
    problems = []
    for index, site in enumerate(sites):
        if not isinstance(site, dict) or not isinstance(site.get("initial_states"), dict):
            continue
        grid = site.get("gridiv")
        location = f"sites[{index}]" if grid is None else f"sites[{index}] (gridiv={grid})"
        for name in ("evetr", "dectr", "grass"):
            surface = site["initial_states"].get(name)
            if not isinstance(surface, dict) or "sdd_id" not in surface:
                continue
            value = _unwrap_scalar(surface["sdd_id"])
            field_path = f"{location}.initial_states.{name}.sdd_id"
            if isinstance(value, Mapping):
                problems.append(
                    f"{field_path} must be a finite number in K d. Supply the initial value "
                    "from this vegetation type's site or restart record. Omit the field "
                    "only when initialising it at zero is intended."
                )
                continue
            # The public model also accepts quoted numbers. Preserve the source form.
            if isinstance(value, str):
                with suppress(ValueError):
                    value = float(value)
            try:
                validate_sdd_id(value, field_path)
            except ValueError as error:
                problems.append(str(error))
    if problems:
        raise YamlUpgradeError("\n".join(problems))


def _with_senescence_check(handler):
    @wraps(handler)
    def migrate(cfg, *, migration_context=None):
        cfg = apply_migration_handler(handler, cfg, migration_context=migration_context)
        validate_vegetation_sdd_raw(cfg)
        return cfg
    return migrate


def _migrate_2026_6_dev15_to_2026_6_dev16(cfg: dict) -> dict:
    validate_vegetation_sdd_raw(cfg)
    return _detached(cfg)


for (_source, _target), _handler in list(_HANDLERS.items()):
    if _target == CURRENT_SCHEMA_VERSION and _source != CURRENT_SCHEMA_VERSION:
        _HANDLERS[(_source, "2026.6.dev15")] = _handler
        _HANDLERS[(_source, _target)] = _with_senescence_check(_handler)
_HANDLERS[("2026.6.dev15", CURRENT_SCHEMA_VERSION)] = _migrate_2026_6_dev15_to_2026_6_dev16
_HANDLERS[(CURRENT_SCHEMA_VERSION, CURRENT_SCHEMA_VERSION)] = _with_senescence_check(_identity)


def _check_and_normalise_integer_doys(cfg: dict) -> dict:
    """Normalise whole-number float DOYs to ``int`` and refuse fractional/invalid values.

    Day-of-year fields (``ie_start``, ``ie_end``, ``startdls``, ``enddls``) are
    integers in ``1..366`` (gh#2101). Legacy whole-number floats such as
    ``86.0`` are normalised to ``86`` without altering model semantics;
    fractional floats (such as ``20.5``), booleans, non-finite numbers,
    malformed strings, or out-of-range integers fail with ``YamlUpgradeError``
    so users replace them explicitly rather than silently truncating or zeroing.
    """
    from ...data_model.core.human_activity import coerce_integer_doy_scalar

    cfg = _detached(cfg)
    sites = cfg.get("sites")
    if not isinstance(sites, list):
        return cfg

    max_dls_doy = _max_dls_doy_for_config(cfg)
    doy_specs = (
        ("irrigation", "ie_start", 366),
        ("irrigation", "ie_end", 366),
        ("anthropogenic_emissions", "startdls", max_dls_doy),
        ("anthropogenic_emissions", "enddls", max_dls_doy),
    )
    pending_logs: list[str] = []

    for index, site in enumerate(sites):
        props = site.get("properties") if isinstance(site, dict) else None
        if not isinstance(props, dict):
            continue
        for section_name, field_name, max_doy in doy_specs:
            section = props.get(section_name)
            if not isinstance(section, dict) or field_name not in section:
                continue
            entry = section[field_name]
            path = f"sites[{index}].properties.{section_name}.{field_name}"
            if (
                isinstance(entry, Mapping)
                and "value" not in entry
                and all(key == "ref" for key in entry)
            ):
                # Empty or ref-only mapping (``{}`` / ``{ref: ...}``): disabled window.
                continue
            if isinstance(entry, Mapping) and "value" in entry:
                raw = entry["value"]
                wrapped = True
            else:
                raw = entry
                wrapped = False

            if raw is None:
                continue

            try:
                coerced = coerce_integer_doy_scalar(raw, path)
            except ValueError as exc:
                raise YamlUpgradeError(
                    f"{exc} Replace fractional or invalid day-of-year values "
                    f"manually with an integer day of year (1..{max_doy}) before upgrading."
                ) from exc

            if not (1 <= coerced <= max_doy):
                raise YamlUpgradeError(
                    f"{path} has out-of-range day-of-year value {coerced}; "
                    f"day-of-year field {field_name} requires an integer day of "
                    f"year between 1 and {max_doy}."
                )

            if type(raw) is not int:
                if wrapped:
                    entry["value"] = coerced
                else:
                    section[field_name] = coerced
                pending_logs.append(
                    f"[yaml-upgrade] normalised {path}: {raw!r} -> {coerced} "
                    "(integer day of year)"
                )

    for message in pending_logs:
        _log(message)
    return cfg


def _migrate_2026_6_dev16_to_2026_6_dev17(cfg: dict) -> dict:
    """Enforce integer day-of-year fields (1..366) for irrigation and DLS."""
    validate_vegetation_sdd_raw(cfg)
    return _check_and_normalise_integer_doys(cfg)


def _with_integer_doy_delta(handler):
    @wraps(handler)
    def migrate(cfg, *, migration_context=None):
        cfg = apply_migration_handler(handler, cfg, migration_context=migration_context)
        return _check_and_normalise_integer_doys(cfg)
    return migrate


for (_source, _target), _handler in list(_HANDLERS.items()):
    if _target == CURRENT_SCHEMA_VERSION and _source != CURRENT_SCHEMA_VERSION:
        _HANDLERS[(_source, "2026.6.dev16")] = _handler
        _HANDLERS[(_source, _target)] = _with_integer_doy_delta(_handler)
_HANDLERS[("2026.6.dev16", CURRENT_SCHEMA_VERSION)] = _migrate_2026_6_dev16_to_2026_6_dev17


def _migrate_2026_6_dev17_to_2026_6_dev18(cfg: dict) -> dict:
    """Record the default EHC surface-coupling change for storage_heat=5 YAMLs."""
    physics = (cfg.get("model") or {}).get("physics") or {}
    storage_heat = next(
        (
            physics[key]
            for key in ("storage_heat", ledger.bridge_columns("ModelPhysics")["storage_heat"])
            if key in physics
        ),
        None,
    )
    if isinstance(storage_heat, dict):
        storage_heat = storage_heat.get("value", storage_heat)
    is_ehc = storage_heat in (5, "5", "ehc", "EHC") or (
        isinstance(storage_heat, dict) and "ehc" in storage_heat
    )
    if is_ehc and "ehc_surface_coupling" not in physics:
        _advise(
            "[yaml-upgrade] model.physics.ehc_surface_coupling omitted with storage_heat=5: "
            "2026.6.dev18 defaults to implicit coupling; set ehc_surface_coupling: explicit "
            "to retain legacy explicit coupling"
        )
    return cfg


def _with_ehc_implicit_default_delta(handler):
    @wraps(handler)
    def migrate(cfg, *, migration_context=None):
        cfg = apply_migration_handler(
            handler, _detached(cfg), migration_context=migration_context
        )
        return _migrate_2026_6_dev17_to_2026_6_dev18(cfg)

    return migrate


for (_source, _target), _handler in list(_HANDLERS.items()):
    if _target == CURRENT_SCHEMA_VERSION and _source != CURRENT_SCHEMA_VERSION:
        _HANDLERS[(_source, "2026.6.dev17")] = _handler
        _HANDLERS[(_source, _target)] = _with_ehc_implicit_default_delta(_handler)
_HANDLERS[("2026.6.dev17", "2026.6.dev17")] = _with_integer_doy_delta(
    _with_senescence_check(_identity)
)
_HANDLERS[("2026.6.dev17", CURRENT_SCHEMA_VERSION)] = _with_ehc_implicit_default_delta(
    _with_integer_doy_delta(_with_senescence_check(_identity))
)
_HANDLERS[(CURRENT_SCHEMA_VERSION, CURRENT_SCHEMA_VERSION)] = _with_integer_doy_delta(
    _with_senescence_check(_identity)
)

_WEEKLY_PROFILE_DAYS: tuple[str, ...] = (
    "monday",
    "tuesday",
    "wednesday",
    "thursday",
    "friday",
    "saturday",
    "sunday",
)


def _weekly_profile_is_asymmetric(profile: object) -> bool:
    """Return True if a WeeklyProfile mapping assigns differing weekday values."""
    if not isinstance(profile, Mapping):
        return False
    if "value" in profile and isinstance(profile["value"], Mapping):
        profile = profile["value"]
    values: list[object] = []
    for day in _WEEKLY_PROFILE_DAYS:
        raw = profile.get(day, 0.0)
        if isinstance(raw, Mapping) and "value" in raw:
            raw = raw["value"]
        if isinstance(raw, float) and math.isnan(raw):
            return True
        if isinstance(raw, str):
            # Quoted numbers compare as numbers; other text compares as text.
            val = _coerce_finite_profile_scalar(raw)
            values.append(val if val is not None else (str, raw))
        elif isinstance(raw, bool) or not isinstance(raw, (int, float)):
            # Do not compare a boolean as equal to a numeric zero or one.
            values.append((type(raw), raw))
        else:
            # Compare numbers exactly, without narrowing large integers.
            values.append(raw)
    first = values[0]
    return any(val != first for val in values[1:])


def _migrate_2026_6_dev18_to_2026_6_dev19(cfg: dict) -> dict:
    """Log an advisory for asymmetric irrigation weekday schedules without rotating keys."""
    sites = cfg.get("sites")
    if not isinstance(sites, list):
        return cfg

    for index, site in enumerate(sites):
        props = site.get("properties") if isinstance(site, Mapping) else None
        irrigation = props.get("irrigation") if isinstance(props, Mapping) else None
        if not isinstance(irrigation, Mapping):
            continue
        for field_name in ("daywat", "daywatper"):
            if field_name not in irrigation:
                continue
            if _weekly_profile_is_asymmetric(irrigation[field_name]):
                _advise(
                    f"[yaml-upgrade] sites[{index}].properties.irrigation.{field_name} "
                    "has an asymmetric weekday schedule: 2026.6.dev19 aligns irrigation "
                    "weekday slots with calendar days (1=Sunday .. 7=Saturday in legacy "
                    "tables, 0=Sunday .. 6=Saturday in df_state). Keys were left "
                    "unchanged; if this YAML was converted from legacy "
                    "SUEWS_Irrigation.txt tables under an earlier schema, verify that "
                    "weekday entries match the intended calendar days."
                )
    return cfg


def _with_irrigation_weekday_advisory_delta(handler):
    @wraps(handler)
    def migrate(cfg, *, migration_context=None):
        cfg = apply_migration_handler(
            handler, _detached(cfg), migration_context=migration_context
        )
        return _migrate_2026_6_dev18_to_2026_6_dev19(cfg)

    return migrate


for (_source, _target), _handler in list(_HANDLERS.items()):
    if _target == CURRENT_SCHEMA_VERSION and _source != CURRENT_SCHEMA_VERSION:
        _HANDLERS[(_source, "2026.6.dev18")] = _handler
        _HANDLERS[(_source, _target)] = _with_irrigation_weekday_advisory_delta(
            _handler
        )
_HANDLERS[("2026.6.dev18", "2026.6.dev18")] = _with_integer_doy_delta(
    _with_senescence_check(_identity)
)
_HANDLERS[("2026.6.dev18", CURRENT_SCHEMA_VERSION)] = (
    _with_irrigation_weekday_advisory_delta(
        _with_integer_doy_delta(_with_senescence_check(_identity))
    )
)
_HANDLERS[(CURRENT_SCHEMA_VERSION, CURRENT_SCHEMA_VERSION)] = _with_integer_doy_delta(
    _with_senescence_check(_identity)
)


def _clear_noncanonical_ten_minute_keys_for_dev9_candidate(candidate: dict) -> None:
    """Sanitise pre-dev20 malformed/colliding 10-minute keys on the dev9 throwaway copy.

    The dev8 -> dev9 observed-soil migration validates a throwaway copy with the
    current ``SUEWSConfig`` model, which enforces dev20 10-minute profile key
    validation. Pre-dev20 ``TenMinuteProfile`` coerced arbitrary dict keys with
    ``str(k)`` while still validating float/None values. Rewrite only mappings
    whose keys fail dev20 validation (and whose values are all None or numeric)
    on that throwaway copy so historical targets ``dev9``..``dev19`` retain
    pre-dev20 behaviour and targeting ``dev20`` fails cleanly with
    ``YamlUpgradeError`` rather than Pydantic ``ValidationError``.
    """
    sites = candidate.get("sites")
    if not isinstance(sites, list):
        return
    for site in sites:
        props = site.get("properties") if isinstance(site, dict) else None
        if not isinstance(props, dict):
            continue
        for section_name, _canonical_field, candidate_names in (
            _TEN_MINUTE_PROFILE_ALIAS_GROUPS
        ):
            section = props.get(section_name)
            if not isinstance(section, dict):
                continue
            for field_name in candidate_names:
                profile = section.get(field_name)
                if not isinstance(profile, dict):
                    continue
                for day_type in ("working_day", "holiday"):
                    day_map = profile.get(day_type)
                    if not isinstance(day_map, dict):
                        continue
                    try:
                        normalise_ten_minute_profile_mapping(day_map)
                        continue
                    except ValueError:
                        pass
                    sanitised: dict[str, float | None] = {}
                    all_values_valid = True
                    for idx, val in enumerate(day_map.values()):
                        if val is None:
                            coerced_val: float | None = None
                        else:
                            try:
                                coerced_val = float(val)
                            except (TypeError, ValueError, OverflowError):
                                all_values_valid = False
                                break
                        sanitised[str((idx % 144) + 1)] = coerced_val
                    if all_values_valid:
                        profile[day_type] = sanitised


def _canonicalise_ten_minute_profile_names_for_dev9_candidate(candidate: dict) -> None:
    """Give 10-minute STEBBS profiles their current field names on the dev9 throwaway copy.

    The current loader reads only the current names, while a dev9..dev24 file
    may still use an alias from ``TEN_MINUTE_PROFILE_ALIAS_GROUPS`` (for
    example ``MetabolismProfile``). Only the copy validated by the dev8 ->
    dev9 observed-soil migration is renamed; the migrated mapping keeps the
    name the file used. A section naming one profile twice is left as it is.
    """
    sites = candidate.get("sites")
    if not isinstance(sites, list):
        return
    for site in sites:
        props = site.get("properties") if isinstance(site, dict) else None
        if not isinstance(props, dict):
            continue
        for section_name, canonical_field, candidate_names in (
            _TEN_MINUTE_PROFILE_ALIAS_GROUPS
        ):
            section = props.get(section_name)
            if not isinstance(section, dict):
                continue
            present = [name for name in candidate_names if name in section]
            if len(present) == 1 and present[0] != canonical_field:
                section[canonical_field] = section.pop(present[0])


def _check_and_normalise_ten_minute_profile_keys(cfg: dict) -> dict:
    """Normalise valid 10-minute STEBBS profile keys and reject malformed/colliding keys."""
    cfg = _detached(cfg)
    sites = cfg.get("sites")
    if not isinstance(sites, list):
        return cfg

    problems: list[str] = []
    pending_logs: list[str] = []

    for index, site in enumerate(sites):
        props = site.get("properties") if isinstance(site, dict) else None
        if not isinstance(props, dict):
            continue
        for section_name, canonical_field, candidate_names in (
            _TEN_MINUTE_PROFILE_ALIAS_GROUPS
        ):
            section = props.get(section_name)
            if not isinstance(section, dict):
                continue
            present = [name for name in candidate_names if name in section]
            if len(present) > 1:
                problems.append(
                    f"sites[{index}].properties.{section_name}: conflicting aliases "
                    f"for '{canonical_field}': {', '.join(repr(n) for n in present)}"
                )
                continue
            for field_name in present:
                profile = section.get(field_name)
                if not isinstance(profile, dict):
                    continue
                for day_type in ("working_day", "holiday"):
                    day_map = profile.get(day_type)
                    if not isinstance(day_map, Mapping):
                        continue
                    path = (
                        f"sites[{index}].properties.{section_name}."
                        f"{field_name}.{day_type}"
                    )
                    try:
                        canonical_map = normalise_ten_minute_profile_mapping(
                            dict(day_map)
                        )
                    except ValueError as exc:
                        problems.append(f"{path}: {exc}")
                        continue
                    has_non_canonical = any(
                        not isinstance(raw_k, str)
                        or normalise_ten_minute_profile_key(raw_k) != raw_k
                        for raw_k in day_map
                    )
                    if has_non_canonical:
                        profile[day_type] = canonical_map
                        pending_logs.append(
                            f"[yaml-upgrade] normalised {path}: non-canonical 10-minute "
                            "profile keys -> canonical '1'..'144' strings"
                        )

    if problems:
        raise YamlUpgradeError("\n".join(problems))

    for message in pending_logs:
        _log(message)
    return cfg


def _with_ten_minute_profile_key_delta(handler):
    @wraps(handler)
    def migrate(cfg, *, migration_context=None):
        cfg = apply_migration_handler(
            handler, _detached(cfg), migration_context=migration_context
        )
        return _check_and_normalise_ten_minute_profile_keys(cfg)

    return migrate


for (_source, _target), _handler in list(_HANDLERS.items()):
    if _target == CURRENT_SCHEMA_VERSION and _source != CURRENT_SCHEMA_VERSION:
        _HANDLERS[(_source, "2026.6.dev19")] = _handler
        _HANDLERS[(_source, _target)] = _with_ten_minute_profile_key_delta(_handler)
_HANDLERS[("2026.6.dev19", "2026.6.dev19")] = _with_integer_doy_delta(
    _with_senescence_check(_identity)
)
_HANDLERS[("2026.6.dev19", CURRENT_SCHEMA_VERSION)] = (
    _with_ten_minute_profile_key_delta(
        _with_integer_doy_delta(_with_senescence_check(_identity))
    )
)
_HANDLERS[(CURRENT_SCHEMA_VERSION, CURRENT_SCHEMA_VERSION)] = (
    _with_ten_minute_profile_key_delta(
        _with_integer_doy_delta(_with_senescence_check(_identity))
    )
)


def _is_present_doy_entry(entry: object) -> bool:
    """Return True when a raw YAML DOY entry carries a non-null scalar value."""
    if entry is None:
        return False
    if isinstance(entry, Mapping):
        if "value" in entry:
            return entry["value"] is not None
        return False
    return True


def _advise_land_cover_and_dst_policy(cfg: dict) -> dict:
    """Log non-mutating advisories for dev21 land-cover sum and half-DST policies."""
    from ...data_model.validation.rules.hard_invariants import (  # noqa: PLC0415
        check_land_cover_fraction_sum,
    )

    sites = cfg.get("sites")
    if not isinstance(sites, list):
        return cfg

    for index, site in enumerate(sites):
        props = site.get("properties") if isinstance(site, Mapping) else None
        if not isinstance(props, Mapping):
            continue

        land_cover = props.get("land_cover")
        if isinstance(land_cover, Mapping) and land_cover:
            fractions: dict[str, object] = {}
            for surface_name, raw_surface in land_cover.items():
                surface_props = raw_surface
                if (
                    isinstance(surface_props, Mapping)
                    and "value" in surface_props
                    and isinstance(surface_props["value"], Mapping)
                ):
                    surface_props = surface_props["value"]
                if not isinstance(surface_props, Mapping) or "sfr" not in surface_props:
                    continue
                sfr_entry = surface_props["sfr"]
                if isinstance(sfr_entry, Mapping) and "value" in sfr_entry:
                    sfr_val = sfr_entry["value"]
                elif isinstance(sfr_entry, Mapping):
                    sfr_val = None
                else:
                    sfr_val = sfr_entry
                if sfr_val is not None:
                    fractions[str(surface_name)] = sfr_val
            if fractions:
                sum_check = check_land_cover_fraction_sum(fractions)
                violation = sum_check.violation
                # What the sum lacks may be the fraction that is not given.
                judged = (
                    len(fractions) == len(LAND_COVER_SURFACES)
                    or sum_check.total > 1.0
                    or (violation and not violation.code.startswith("land_cover."))
                )
                if judged and violation is not None:
                    _advise(
                        f"[yaml-upgrade] sites[{index}].properties.land_cover: "
                        f"{violation.message.rstrip('.')}. The validator "
                        "and the engine refuse these fractions."
                    )

        anthro = props.get("anthropogenic_emissions")
        if isinstance(anthro, Mapping):
            start_present = _is_present_doy_entry(anthro.get("startdls"))
            end_present = _is_present_doy_entry(anthro.get("enddls"))
            if start_present != end_present:
                _advise(
                    f"[yaml-upgrade] sites[{index}].properties.anthropogenic_emissions: "
                    "only one of startdls/enddls is specified. Schema 2026.6.dev21 "
                    "treats half-specified daylight saving as a blocking validation error "
                    "unless both bounds are set, both are omitted/null, or the file "
                    "is validated with --science-fixes apply."
                )

    return cfg


def _with_land_cover_and_dst_advisory_delta(handler):
    @wraps(handler)
    def migrate(cfg, *, migration_context=None):
        cfg = apply_migration_handler(
            handler, _detached(cfg), migration_context=migration_context
        )
        return _advise_land_cover_and_dst_policy(cfg)

    return migrate


for (_source, _target), _handler in list(_HANDLERS.items()):
    if _target == CURRENT_SCHEMA_VERSION and _source != CURRENT_SCHEMA_VERSION:
        _HANDLERS[(_source, "2026.6.dev20")] = _handler
        _HANDLERS[(_source, _target)] = _with_land_cover_and_dst_advisory_delta(
            _handler
        )
_HANDLERS[("2026.6.dev20", "2026.6.dev20")] = _with_ten_minute_profile_key_delta(
    _with_integer_doy_delta(_with_senescence_check(_identity))
)
_HANDLERS[("2026.6.dev20", CURRENT_SCHEMA_VERSION)] = (
    _with_land_cover_and_dst_advisory_delta(
        _with_ten_minute_profile_key_delta(
            _with_integer_doy_delta(_with_senescence_check(_identity))
        )
    )
)


def _clear_non_owning_vertical_layer_optical_keys_for_dev9_candidate(
    candidate: dict,
) -> dict:
    """Sanitise pre-dev22 vertical-layer optical inputs on the dev9 throwaway copy.

    The dev8 -> dev9 observed-soil migration validates a throwaway copy with the
    current ``SUEWSConfig`` model, which enforces dev22 non-optional facet optical
    fields and warns on deprecated cross-facet keys. Clear both cross-facet
    keys and explicit owning nulls on that throwaway copy so historical targets
    ``dev9``..``dev21`` retain pre-dev22 behaviour while targeting ``dev22``
    rejects explicit owning nulls via ``YamlUpgradeError``.
    """
    cleaned, _ = strip_vertical_layer_cross_facet_keys_in_raw_config(candidate)
    cleaned, _ = collect_and_clear_vertical_layer_optical_nulls_in_raw_config(
        cleaned, clear_nulls=True
    )
    return cleaned if isinstance(cleaned, dict) else candidate


def _strip_non_owning_vertical_layer_optical_keys(cfg: dict) -> dict:
    """Enforce dev22 non-null owning optical fields and drop cross-facet keys."""
    raw_sites = cfg.get("sites") if isinstance(cfg, dict) else None
    _, null_hits = collect_and_clear_vertical_layer_optical_nulls_in_raw_config(
        cfg, clear_nulls=False
    )
    if null_hits:
        problems = []
        for site_idx, facet_attr, layer_idx, owning_key in null_hits:
            site_obj = (
                raw_sites[site_idx]
                if isinstance(raw_sites, list) and site_idx < len(raw_sites)
                else None
            )
            prefix = (
                f"{_format_site_label(site_idx, site_obj)} "
                f"properties.vertical_layers.{facet_attr}[{layer_idx}]"
            )
            problems.append(
                f"{prefix}.{owning_key}: explicit null is disallowed in schema "
                "2026.6.dev22; supply a finite number or omit the field to use the default."
            )
        raise YamlUpgradeError("\n".join(problems))

    result, removed = strip_vertical_layer_cross_facet_keys_in_raw_config(cfg)
    for site_idx, facet_attr, layer_idx, key, owner_path in removed:
        site_obj = (
            raw_sites[site_idx]
            if isinstance(raw_sites, list) and site_idx < len(raw_sites)
            else None
        )
        prefix = (
            f"{_format_site_label(site_idx, site_obj)} "
            f"properties.vertical_layers.{facet_attr}[{layer_idx}]"
        )
        _advise(
            f"[yaml-upgrade] {prefix}: dropped {key!r} "
            f"(deprecated cross-facet key ignored on {facet_attr}; owned by {owner_path})"
        )
    return result


def _with_vertical_layer_split_delta(handler):
    @wraps(handler)
    def migrate(cfg, *, migration_context=None):
        cfg = apply_migration_handler(
            handler, _detached(cfg), migration_context=migration_context
        )
        return _strip_non_owning_vertical_layer_optical_keys(cfg)

    return migrate


for (_source, _target), _handler in list(_HANDLERS.items()):
    if _target == CURRENT_SCHEMA_VERSION and _source != CURRENT_SCHEMA_VERSION:
        _HANDLERS[_source, "2026.6.dev21"] = _handler
        _HANDLERS[_source, _target] = _with_vertical_layer_split_delta(_handler)
_HANDLERS["2026.6.dev21", "2026.6.dev21"] = _with_land_cover_and_dst_advisory_delta(
    _with_ten_minute_profile_key_delta(
        _with_integer_doy_delta(_with_senescence_check(_identity))
    )
)
_HANDLERS["2026.6.dev21", CURRENT_SCHEMA_VERSION] = _with_vertical_layer_split_delta(
    _with_land_cover_and_dst_advisory_delta(
        _with_ten_minute_profile_key_delta(
            _with_integer_doy_delta(_with_senescence_check(_identity))
        )
    )
)
_HANDLERS[CURRENT_SCHEMA_VERSION, CURRENT_SCHEMA_VERSION] = (
    _with_vertical_layer_split_delta(
        _with_land_cover_and_dst_advisory_delta(
            _with_ten_minute_profile_key_delta(
                _with_integer_doy_delta(_with_senescence_check(_identity))
            )
        )
    )
)


def _is_observed_lai_mode(cfg: Mapping) -> bool:
    """Return True when model.physics explicitly selects observed LAI (0/'observed')."""
    model = cfg.get("model")
    physics = model.get("physics") if isinstance(model, Mapping) else None
    if not isinstance(physics, Mapping):
        return False
    for key in ledger.known_spellings("ModelPhysics", "laimethod", own_only=True):
        if key not in physics:
            continue
        raw = physics[key]
        if isinstance(raw, Mapping) and "value" in raw:
            raw = raw["value"]
        if isinstance(raw, bool):
            continue
        if raw == 0:
            return True
        if isinstance(raw, str) and raw.strip().lower() in ("0", "observed"):
            return True
    return False


def _advise_lai_daily_increment_phenology(cfg: dict) -> dict:
    """State "no threshold" and log an advisory for modelled LAI upgraded to dev23.

    The degree-day thresholds ``gdd_base`` and ``sdd_base`` came with dev23, so an
    older file cannot give them. Zero says what such a file means: leaf growth and
    leaf fall wait for no threshold.
    """
    if _is_observed_lai_mode(cfg):
        return cfg

    sites = cfg.get("sites")
    if not isinstance(sites, list):
        return cfg

    for index, site in enumerate(sites):
        if not isinstance(site, Mapping):
            continue
        props = site.get("properties")
        land_cover = props.get("land_cover") if isinstance(props, Mapping) else None
        init_states = site.get("initial_states")

        has_lai_cfg = False
        if isinstance(land_cover, Mapping):
            for surf in ("evetr", "dectr", "grass"):
                surf_cfg = land_cover.get(surf)
                lai = surf_cfg.get("lai") if isinstance(surf_cfg, Mapping) else None
                if isinstance(lai, Mapping):
                    has_lai_cfg = True
                    lai.setdefault("gdd_base", 0.0)
                    lai.setdefault("sdd_base", 0.0)

        has_nonzero_sdd = False
        if isinstance(init_states, Mapping):
            for surf in ("evetr", "dectr", "grass"):
                surf_init = init_states.get(surf)
                if not isinstance(surf_init, Mapping) or "sdd_id" not in surf_init:
                    continue
                raw_sdd = surf_init["sdd_id"]
                if isinstance(raw_sdd, Mapping) and "value" in raw_sdd:
                    raw_sdd = raw_sdd["value"]
                sdd = _coerce_finite_profile_scalar(raw_sdd)
                if sdd is not None and sdd != 0:
                    has_nonzero_sdd = True
                    break

        if has_lai_cfg or has_nonzero_sdd:
            _advise(
                f"[yaml-upgrade] {_format_site_label(index, site)}: schema "
                "2026.6.dev23 computes modelled LAI from daily GDD/SDD "
                "increments within fixed growth/senescence seasons (DOY 15 / "
                "196, swapped in the southern hemisphere). Given values were "
                "left unchanged and gdd_base and sdd_base are written as 0, which "
                "means no threshold; existing lai_power coefficients (and any non-zero "
                "initial sdd_id) need retuning for the daily-increment "
                "formulation, and the model ignores the legacy fields "
                "gdd_full, sdd_full and lai_type (set gdd_base/sdd_base for "
                "onset thresholds)."
            )

    return cfg


def _with_lai_daily_increment_advisory_delta(handler):
    @wraps(handler)
    def migrate(cfg, *, migration_context=None):
        cfg = apply_migration_handler(
            handler, _detached(cfg), migration_context=migration_context
        )
        return _advise_lai_daily_increment_phenology(cfg)

    return migrate


_LEGACY_SHIPPED_661: tuple[float, ...] = (
    0.57, 0.45, 0.43, 0.4, 0.4, 0.45, 0.71, 1.2,
    1.44, 1.29, 1.28, 1.31, 1.3, 1.32, 1.35, 1.44,
    1.51, 1.41, 1.14, 0.99, 0.86, 0.85, 0.8, 0.7,
)
_LEGACY_SHIPPED_662: tuple[float, ...] = (
    0.65, 0.49, 0.46, 0.47, 0.47, 0.53, 0.7, 1.13,
    1.37, 1.37, 1.3, 1.37, 1.33, 1.3, 1.27, 1.36,
    1.44, 1.3, 1.1, 0.98, 0.84, 0.9, 0.87, 0.74,
)
_CANONICAL_POPPROF_801: tuple[float, ...] = (
    1.0, 1.0, 1.0, 1.0, 1.0, 1.5, 2.0, 2.0,
    2.0, 2.0, 2.0, 2.0, 2.0, 2.0, 2.0, 2.0,
    2.0, 2.0, 2.0, 2.0, 2.0, 1.5, 1.0, 1.0,
)
_CANONICAL_POPPROF_802: tuple[float, ...] = (
    1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0,
    1.5, 2.0, 2.0, 2.0, 2.0, 2.0, 2.0, 2.0,
    2.0, 2.0, 2.0, 2.0, 2.0, 2.0, 1.5, 1.0,
)
_CANONICAL_ACTIVITY_55663: tuple[float, ...] = (
    1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.5,
    2.0, 2.0, 2.0, 2.0, 2.0, 2.0, 2.0, 2.0,
    2.0, 2.0, 2.0, 2.0, 2.0, 2.0, 1.5, 1.0,
)
_CANONICAL_ACTIVITY_55664: tuple[float, ...] = (
    1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0,
    1.5, 2.0, 2.0, 2.0, 2.0, 2.0, 2.0, 2.0,
    2.0, 2.0, 2.0, 2.0, 2.0, 2.0, 1.5, 1.0,
)


def _hourly_tuple_to_dict(values: tuple[float, ...]) -> dict[str, float]:
    return {str(hour): val for hour, val in enumerate(values, start=1)}


def _extract_complete_24hr_values(day_map: Mapping) -> list[float] | None:
    """Return 24 finite float values ordered hours 1..24 if all 24 slots are numeric."""
    from ...data_model.core.profile import normalise_hourly_profile_mapping  # noqa: PLC0415

    try:
        normalised = normalise_hourly_profile_mapping(dict(day_map))
    except ValueError:
        return None
    if len(normalised) != 24:
        return None
    values: list[float] = []
    for hour in range(1, 25):
        fval = _coerce_finite_profile_scalar(normalised.get(str(hour)))
        if fval is None:
            return None
        values.append(fval)
    return values


def _matches_profile_sequence(
    values: list[float], reference: tuple[float, ...], tol: float = 1e-6
) -> bool:
    return len(values) == 24 and all(
        abs(actual - expected) <= tol for actual, expected in zip(values, reference)
    )


def _set_detached_day_night_profile_day(
    sites_list: list,
    site_idx: int,
    section_name: str,
    field_name: str,
    day_type: str,
    new_day_map: dict[str, float],
) -> dict:
    """Replace one day-type mapping on a detached dict chain (safe under YAML anchors)."""
    site = dict(sites_list[site_idx])
    props = dict(site["properties"])
    anthro = dict(props["anthropogenic_emissions"])
    section = dict(anthro[section_name])
    profile = dict(section[field_name])
    profile[day_type] = new_day_map
    section[field_name] = profile
    anthro[section_name] = section
    props["anthropogenic_emissions"] = anthro
    site["properties"] = props
    sites_list[site_idx] = site
    return profile


def _clear_pre_dev24_day_night_profiles_for_dev9_candidate(candidate: dict) -> dict:
    """Strip pre-dev24 day/night profile fields from the dev9 throwaway validation copy.

    The dev8 -> dev9 observed-soil migration validates a throwaway copy against
    the current ``SUEWSConfig`` model, which enforces dev24 ``[1.0, 2.0]``
    bounds on ``popprof_24hr`` and ``profile_human_activity_24hr``. Removing
    those fields on the throwaway copy lets historical targets (``dev9``..``dev23``)
    preserve pre-dev24 profiles unchanged while targets ``>= 2026.6.dev24``
    still run ``_migrate_day_night_hourly_profiles`` on the real result.
    """
    sites = candidate.get("sites")
    if not isinstance(sites, list):
        return candidate
    cleaned = dict(candidate)
    cleaned_sites = list(sites)
    for idx, site in enumerate(cleaned_sites):
        if not isinstance(site, dict):
            continue
        props = site.get("properties")
        anthro = (
            props.get("anthropogenic_emissions") if isinstance(props, dict) else None
        )
        if not isinstance(anthro, dict):
            continue
        changed = False
        new_anthro = dict(anthro)
        for section_name, field_names in (
            ("heat", ("popprof_24hr",)),
            (
                "co2",
                ledger.known_spellings(
                    "CO2Params", "profile_human_activity_24hr", own_only=True
                ),
            ),
        ):
            section = new_anthro.get(section_name)
            if not isinstance(section, dict):
                continue
            if any(fname in section for fname in field_names):
                new_section = dict(section)
                for fname in field_names:
                    new_section.pop(fname, None)
                new_anthro[section_name] = new_section
                changed = True
        if changed:
            new_props = dict(props)
            new_props["anthropogenic_emissions"] = new_anthro
            new_site = dict(site)
            new_site["properties"] = new_props
            cleaned_sites[idx] = new_site
    cleaned["sites"] = cleaned_sites
    return cleaned


_PROFILE_ADVISORIES: ContextVar[list[str] | None] = ContextVar(
    "_yaml_profile_advisories", default=None
)


@contextmanager
def collect_profile_advisories() -> Iterator[list[str]]:
    """Collect one file's hourly profile rewrites without redirecting the upgrade log."""
    messages: list[str] = []
    token = _PROFILE_ADVISORIES.set(messages)
    try:
        yield messages
    finally:
        _PROFILE_ADVISORIES.reset(token)


def _advise_profile_rewrite(message: str) -> None:
    _advise(message)
    messages = _PROFILE_ADVISORIES.get()
    if messages is not None:
        messages.append(message)


def _migrate_day_night_hourly_profiles(cfg: dict) -> dict:
    """Enforce the kernel's [1.0, 2.0] scale on population and human-activity profiles (#2043).

    - Profiles already in [1.0, 2.0] are left untouched.
    - Legacy uniform 1/24 defaults are upgraded to uniform 1.0 (night level).
    - Known shipped off-scale London QF profiles (legacy 661/662 copied into
      pre-2026.6.dev24 sample configs) are replaced with the canonical [1.0, 2.0]
      legacy population (801/802) and UK human-activity (55663/55664) profiles.
    - Any other out-of-range or non-finite profile raises YamlUpgradeError so
      custom user profiles are never silently distorted.
    """
    sites = cfg.get("sites")
    if not isinstance(sites, list):
        return cfg

    result = _detached(cfg)
    profile_specs = (
        (
            "heat",
            "popprof_24hr",
            {
                "working_day": (_CANONICAL_POPPROF_801, "801"),
                "holiday": (_CANONICAL_POPPROF_802, "802"),
            },
        ),
        (
            "co2",
            "profile_human_activity_24hr",
            {
                "working_day": (_CANONICAL_ACTIVITY_55663, "55663"),
                "holiday": (_CANONICAL_ACTIVITY_55664, "55664"),
            },
        ),
        (
            "co2",
            ledger.bridge_columns("CO2Params")["profile_human_activity_24hr"],
            {
                "working_day": (_CANONICAL_ACTIVITY_55663, "55663"),
                "holiday": (_CANONICAL_ACTIVITY_55664, "55664"),
            },
        ),
    )

    for index in range(len(result["sites"])):
        site = result["sites"][index]
        if not isinstance(site, dict):
            continue
        props = site.get("properties")
        anthro = (
            props.get("anthropogenic_emissions") if isinstance(props, dict) else None
        )
        if not isinstance(anthro, dict):
            continue
        site_label = _format_site_label(index, site)

        for section_name, field_name, replacements in profile_specs:
            # Re-read from result["sites"][index] after any detached writes so
            # subsequent fields see the updated dict chain without mutating
            # shared YAML anchor/alias targets.
            site = result["sites"][index]
            anthro = site["properties"]["anthropogenic_emissions"]
            section = anthro.get(section_name)
            if not isinstance(section, dict):
                continue
            profile = section.get(field_name)
            if not isinstance(profile, dict):
                continue

            for day_type in ("working_day", "holiday"):
                day_map = profile.get(day_type)
                if not isinstance(day_map, dict) or not day_map:
                    continue

                from ...data_model.core.profile import (  # noqa: PLC0415
                    normalise_hourly_profile_mapping,
                )

                try:
                    normalised_day_map = normalise_hourly_profile_mapping(dict(day_map))
                except ValueError as exc:
                    raise YamlUpgradeError(
                        f"{site_label}: anthropogenic_emissions.{section_name}."
                        f"{field_name}.{day_type} has invalid or colliding hour keys: {exc}"
                    ) from exc

                bad_entries: list[str] = []
                for raw_k, raw_v in normalised_day_map.items():
                    if raw_v is None:
                        continue
                    fval = _coerce_finite_profile_scalar(raw_v)
                    if fval is None or not (1.0 <= fval <= 2.0):
                        bad_entries.append(f"{raw_k}={raw_v!r}")

                if not bad_entries:
                    continue

                complete = _extract_complete_24hr_values(normalised_day_map)
                if complete is not None and all(
                    abs(v - (1.0 / 24.0)) <= 1e-5 for v in complete
                ):
                    profile = _set_detached_day_night_profile_day(
                        result["sites"],
                        index,
                        section_name,
                        field_name,
                        day_type,
                        {str(h): 1.0 for h in range(1, 25)},
                    )
                    _advise_profile_rewrite(
                        f"[yaml-upgrade] {site_label}: upgraded "
                        f"anthropogenic_emissions.{section_name}.{field_name}.{day_type} "
                        "from legacy uniform 1/24 default to uniform 1.0 (night level "
                        "on the kernel's [1.0, 2.0] scale)."
                    )
                    continue

                if complete is not None and (
                    _matches_profile_sequence(complete, _LEGACY_SHIPPED_661)
                    or _matches_profile_sequence(complete, _LEGACY_SHIPPED_662)
                ):
                    target_seq, target_code = replacements[day_type]
                    source_code = (
                        "661"
                        if _matches_profile_sequence(complete, _LEGACY_SHIPPED_661)
                        else "662"
                    )
                    profile = _set_detached_day_night_profile_day(
                        result["sites"],
                        index,
                        section_name,
                        field_name,
                        day_type,
                        _hourly_tuple_to_dict(target_seq),
                    )
                    _advise_profile_rewrite(
                        f"[yaml-upgrade] {site_label}: replaced off-scale shipped "
                        f"London QF profile ({source_code}) in "
                        f"anthropogenic_emissions.{section_name}.{field_name}.{day_type} "
                        f"with canonical [1.0, 2.0] legacy profile {target_code} "
                        "(1.0 = night, 2.0 = day); review if your site uses a custom "
                        "diurnal population/activity schedule."
                    )
                    continue

                preview = ", ".join(bad_entries[:6])
                if len(bad_entries) > 6:
                    preview += f", ... ({len(bad_entries)} total)"
                raise YamlUpgradeError(
                    f"{site_label}: anthropogenic_emissions.{section_name}.{field_name}."
                    f"{day_type} contains value(s) outside the kernel's [1.0, 2.0] "
                    f"transition scale ({preview}). Rescale this profile onto "
                    "[1.0, 2.0] (1.0 = night, 2.0 = day, values in between = "
                    "transition) before upgrading to schema 2026.6.dev24."
                )

    return result


def _with_day_night_profile_scale_delta(handler):
    @wraps(handler)
    def migrate(cfg, *, migration_context=None):
        cfg = apply_migration_handler(
            handler, _detached(cfg), migration_context=migration_context
        )
        return _migrate_day_night_hourly_profiles(cfg)

    return migrate


for (_source, _target), _handler in list(_HANDLERS.items()):
    if _target == CURRENT_SCHEMA_VERSION and _source != CURRENT_SCHEMA_VERSION:
        _HANDLERS[_source, "2026.6.dev22"] = _handler
        _HANDLERS[_source, _target] = _with_lai_daily_increment_advisory_delta(_handler)
_HANDLERS["2026.6.dev22", "2026.6.dev22"] = _with_vertical_layer_split_delta(
    _with_land_cover_and_dst_advisory_delta(
        _with_ten_minute_profile_key_delta(
            _with_integer_doy_delta(_with_senescence_check(_identity))
        )
    )
)
_HANDLERS["2026.6.dev22", CURRENT_SCHEMA_VERSION] = (
    _with_lai_daily_increment_advisory_delta(
        _with_vertical_layer_split_delta(
            _with_land_cover_and_dst_advisory_delta(
                _with_ten_minute_profile_key_delta(
                    _with_integer_doy_delta(_with_senescence_check(_identity))
                )
            )
        )
    )
)
_HANDLERS[CURRENT_SCHEMA_VERSION, CURRENT_SCHEMA_VERSION] = (
    _with_vertical_layer_split_delta(
        _with_land_cover_and_dst_advisory_delta(
            _with_ten_minute_profile_key_delta(
                _with_integer_doy_delta(_with_senescence_check(_identity))
            )
        )
    )
)

for (_source, _target), _handler in list(_HANDLERS.items()):
    if _target == CURRENT_SCHEMA_VERSION and _source != CURRENT_SCHEMA_VERSION:
        _HANDLERS[_source, "2026.6.dev23"] = _handler
        _HANDLERS[_source, _target] = _with_day_night_profile_scale_delta(_handler)
_HANDLERS["2026.6.dev23", "2026.6.dev23"] = _with_vertical_layer_split_delta(
    _with_land_cover_and_dst_advisory_delta(
        _with_ten_minute_profile_key_delta(
            _with_integer_doy_delta(_with_senescence_check(_identity))
        )
    )
)
_HANDLERS["2026.6.dev23", CURRENT_SCHEMA_VERSION] = (
    _with_day_night_profile_scale_delta(
        _with_vertical_layer_split_delta(
            _with_land_cover_and_dst_advisory_delta(
                _with_ten_minute_profile_key_delta(
                    _with_integer_doy_delta(_with_senescence_check(_identity))
                )
            )
        )
    )
)
_HANDLERS[CURRENT_SCHEMA_VERSION, CURRENT_SCHEMA_VERSION] = (
    _with_day_night_profile_scale_delta(
        _with_vertical_layer_split_delta(
            _with_land_cover_and_dst_advisory_delta(
                _with_ten_minute_profile_key_delta(
                    _with_integer_doy_delta(_with_senescence_check(_identity))
                )
            )
        )
    )
)

# 2026.6.dev25 (#2690): the loader reads only the current schema. Up to
# 2026.6.dev24 the loader itself repaired older spellings and shapes in any
# document it read; this step does exactly those repairs and nothing else, so
# a document gets the meaning the 2026.6.dev24 loader gave it. The checks of
# 2026.6.dev24 run before it (#3055).


_LOADER_RENAME_CLASSES: tuple[str, ...] = (
    "ModelPhysics",
    "LAIParams",
    "SurfaceProperties",
    "VegetatedSurfaceProperties",
    "EvetrProperties",
    "DectrProperties",
    "SnowParams",
    "ArchetypeProperties",
    "StebbsProperties",
    "CO2Params",
    "BuildingLayer",
)


def _loader_class_renames(cls_name: str) -> dict[str, str]:
    """Derive the 2026.6.dev24 loader's rename map for *cls_name* from the ledger.

    Up to 2026.6.dev24 the Pydantic validators renamed every spelling left
    after 2026.4 (the #1256+ naming sweep and #1830 accepted spellings) plus
    the #1723 AnOHM shims on ``SurfaceProperties``, leaving
    ``outer_cap_fraction`` for ``_fold_loader_physics`` to fold directly.
    """
    leaving: dict[str, ledger.Event] = {}
    for event in ledger.EVENTS:
        if event.owner == cls_name and event.kind in {"rename", "accept"} and event.old:
            leaving.setdefault(event.old, event)
    return {
        old: new
        # At dev31: the air temperatures were still STEBBS fields (#2932).
        for old, new in ledger.old_spellings(cls_name, "2026.6.dev31").items()
        if old in leaving
        and old != "outer_cap_fraction"
        and (
            ledger.precedes("2026.4", leaving[old].at)
            or leaving[old].ref == "#1723"
        )
    }


@cache
def _loader_rename_tables() -> dict:
    """Return the per-class rename tables the 2026.6.dev24 loader applied.

    Derived from the field-name ledger (#2690) and keyed by data-model class
    name; a subclass also receives its bases' tables (validators are
    inherited), bases first.
    """
    return {
        cls_name: (_loader_class_renames(cls_name),)
        for cls_name in _LOADER_RENAME_CLASSES
    }


def _model_classes_in(annotation) -> list:
    """Return the pydantic model classes an annotation can hold."""
    import typing

    from pydantic import BaseModel

    found: list = []
    stack = [annotation]
    while stack:
        item = stack.pop()
        if isinstance(item, type) and issubclass(item, BaseModel):
            if item not in found:
                found.append(item)
            continue
        stack.extend(typing.get_args(item))
    return found


def _rename_node(node: dict, cls, tables: dict, path: str) -> None:
    """Apply, in place, the rename tables the loader applied to ``cls``."""
    for base in reversed(cls.__mro__):
        for table in tables.get(base.__name__, ()):
            for old_name, new_name in table.items():
                if old_name not in node:
                    continue
                if new_name in node:
                    raise YamlUpgradeError(
                        f"{path or '<root>'}: both {old_name!r} (old spelling) and "
                        f"{new_name!r} are present. Keep only {new_name!r}."
                    )
                node[new_name] = node.pop(old_name)
                _log(f"[yaml-upgrade]   renamed {path}.{old_name} -> {new_name}")


def _walk_loader_renames(node, cls, tables: dict, path: str) -> None:
    """Rename old spellings class by class, from the root down."""
    if isinstance(node, list):
        for index, item in enumerate(node):
            _walk_loader_renames(item, cls, tables, f"{path}[{index}]")
        return
    if not isinstance(node, dict):
        return
    _rename_node(node, cls, tables, path)
    if cls.__name__ == "ModelPhysics":
        _fold_loader_physics(node, path)
    if cls.__name__ == "ModelControl":
        _move_loader_control_files(node, path)
    fields = getattr(cls, "model_fields", {})
    by_key = {}
    for name, info in fields.items():
        by_key[name] = info
        if info.alias:
            by_key[info.alias] = info
    for key, value in node.items():
        info = by_key.get(key)
        # OutputControl is a single block. Leave malformed values (including
        # lists of mappings) intact for validation while migrating siblings.
        if cls.__name__ == "ModelControl" and key == "output" and not isinstance(value, Mapping):
            continue
        if info is None or not isinstance(value, (dict, list)):
            continue
        child = f"{path}.{key}" if path else key
        for child_cls in _model_classes_in(info.annotation):
            if child_cls.__name__ in {"RefValue", "Reference"}:
                continue
            _walk_loader_renames(value, child_cls, tables, child)


_LOADER_STEBBS_REFVALUE_KEYS = frozenset({"value", "ref", "units"})


def _loader_stebbs_leaf_renames() -> dict[str, str]:
    """Return ``{flat_or_legacy_key: nested_leaf}`` for STEBBS switches from the ledger."""
    return ledger.folded_leaves("ModelPhysics", "stebbs", own_only=True)


def _loader_stebbs_nested_keys() -> frozenset[str]:
    """Keys that identify a nested ``stebbs`` block (``ref`` deliberately excluded)."""
    leaf_renames = _loader_stebbs_leaf_renames()
    return frozenset({
        "enabled",
        *ledger.spellings_of("StebbsPhysics", "parameters", include_retired=True),
        *STEBBS_PUBLIC_KEY_ALIASES,
        *leaf_renames.keys(),
        *leaf_renames.values(),
    })


def _loader_is_stebbs_refvalue_scalar(entry: object) -> bool:
    return (
        isinstance(entry, Mapping)
        and "value" in entry
        and set(entry) <= _LOADER_STEBBS_REFVALUE_KEYS
    )


def _loader_decompose_stebbs_master(entry: object) -> tuple[object, object]:
    """Split a legacy ``stebbs`` master toggle into (enabled, parameters) dicts."""
    ref = entry.get("ref") if isinstance(entry, Mapping) else None

    def _wrapped(value: object, *, carry_ref: bool = False) -> dict:
        wrapped = {"value": value}
        if carry_ref and ref is not None:
            wrapped["ref"] = ref
        return wrapped

    if isinstance(entry, Mapping) and "value" not in entry:
        raise ValueError(
            "Legacy 'stebbs' mappings must use a 'value' key; use "
            "'stebbs.enabled' / 'stebbs.parameters' for the nested form."
        )

    entry = coerce_nested_to_flat("stebbs", entry)
    raw = entry["value"] if isinstance(entry, Mapping) and "value" in entry else entry
    if isinstance(raw, bool):
        code = int(raw)
    elif isinstance(raw, int):
        code = raw
    elif isinstance(raw, float) and raw.is_integer():
        code = int(raw)
    else:
        raise ValueError(
            "Legacy 'stebbs' master toggle expects integer 0, 1, or 2."
        )
    if code == 0:
        return _wrapped(False, carry_ref=True), _wrapped(1)
    if code == 1:
        return _wrapped(True, carry_ref=True), _wrapped(1)
    if code == 2:
        return _wrapped(True, carry_ref=True), _wrapped(2)
    raise ValueError("Legacy 'stebbs' master toggle expects integer 0, 1, or 2.")


def _loader_stebbs_leaf_alias_conflicts(
    values: Mapping[str, object],
) -> list[tuple[str, list[str]]]:
    present_by_leaf: dict[str, list[str]] = {}
    for old_key, nested_leaf in _loader_stebbs_leaf_renames().items():
        if old_key in values:
            present_by_leaf.setdefault(nested_leaf, []).append(old_key)
    return [
        (leaf, sorted(keys))
        for leaf, keys in sorted(present_by_leaf.items())
        if len(keys) > 1
    ]


def _loader_format_stebbs_leaf_alias_conflicts(
    conflicts: list[tuple[str, list[str]]],
) -> str:
    return "; ".join(
        f"{', '.join(keys)} -> stebbs.{leaf}" for leaf, keys in conflicts
    )


def _loader_normalise_stebbs_block_aliases(
    stebbs_block: dict,
) -> tuple[dict, list[str]]:

    for old_key, nested_leaf in STEBBS_PUBLIC_KEY_ALIASES.items():
        if old_key not in stebbs_block:
            continue
        if nested_leaf in stebbs_block:
            raise ValueError(
                "Multiple nested STEBBS physics switches map to the same nested leaf "
                f"({old_key}, {nested_leaf} -> stebbs.{nested_leaf}). Use only one "
                "spelling."
            )
        stebbs_block[nested_leaf] = stebbs_block.pop(old_key)

    leaf_conflicts = _loader_stebbs_leaf_alias_conflicts(stebbs_block)
    if leaf_conflicts:
        raise ValueError(
            "Multiple nested STEBBS physics switches map to the same nested leaf "
            f"({_loader_format_stebbs_leaf_alias_conflicts(leaf_conflicts)}). Use only "
            "one spelling."
        )

    moved: list[str] = []
    for old_key, nested_leaf in _loader_stebbs_leaf_renames().items():
        if old_key == nested_leaf or old_key not in stebbs_block:
            continue
        value = stebbs_block.pop(old_key)
        if nested_leaf not in stebbs_block:
            stebbs_block[nested_leaf] = value
        moved.append(f"stebbs.{old_key}")
    return stebbs_block, moved


def fold_stebbs_physics(
    values: dict, class_name: str, *, warn: bool = True
) -> dict:
    """Fold legacy flat STEBBS switches under a nested ``stebbs`` object."""
    if not isinstance(values, dict):
        return values

    existing = values.get("stebbs")
    if (
        existing is not None
        and not isinstance(existing, (Mapping, int, float, bool, str))
        and (hasattr(existing, "enabled") or hasattr(existing, "parameters"))
    ):
        flat_conflicts = _stebbs_flat_leaf_siblings(values)
        if flat_conflicts:
            raise ValueError(
                f"{class_name}: both nested 'stebbs' and flat STEBBS physics "
                f"switches ({', '.join(flat_conflicts)}) are present. Use only "
                "the nested 'stebbs' form."
            )
        return values

    nested_keys = _loader_stebbs_nested_keys()
    nested_already = (
        isinstance(existing, Mapping)
        and not _loader_is_stebbs_refvalue_scalar(existing)
        and (not existing or any(k in existing for k in nested_keys))
    )

    moved: list[str] = []
    if nested_already:
        stebbs_block, nested_moves = _loader_normalise_stebbs_block_aliases(
            dict(existing)
        )
        moved.extend(nested_moves)
        flat_conflicts = _stebbs_flat_leaf_siblings(values)
        if flat_conflicts:
            raise ValueError(
                f"{class_name}: both nested 'stebbs' and flat STEBBS physics "
                f"switches ({', '.join(flat_conflicts)}) are present. Use only "
                "the nested 'stebbs' form."
            )
    else:
        stebbs_block = {}
        if "stebbs" in values:
            enabled, parameters = _loader_decompose_stebbs_master(values.pop("stebbs"))
            stebbs_block["enabled"] = enabled
            stebbs_block["parameters"] = parameters
            moved.append("stebbs")

    leaf_conflicts = _loader_stebbs_leaf_alias_conflicts(values)
    if leaf_conflicts:
        raise ValueError(
            f"{class_name}: multiple flat STEBBS physics switches map to the "
            f"same nested leaf ({_loader_format_stebbs_leaf_alias_conflicts(leaf_conflicts)}). "
            "Use only one spelling."
        )

    for flat_key, nested_leaf in _loader_stebbs_leaf_renames().items():
        if flat_key in values:
            if nested_leaf in stebbs_block:
                values.pop(flat_key)
            else:
                stebbs_block[nested_leaf] = values.pop(flat_key)
            moved.append(flat_key)

    if not nested_already and not stebbs_block and not moved:
        return values

    if stebbs_block:
        values["stebbs"] = stebbs_block

    if moved and warn:
        warnings.warn(
            f"{class_name}: flat STEBBS physics switches "
            f"({', '.join(sorted(set(moved)))}) are deprecated; they now live "
            "under the nested 'stebbs' object (e.g. "
            "'stebbs.enabled', 'stebbs.capacitance'). See gh#1456.",
            DeprecationWarning,
            stacklevel=4,
        )

    return values


def _fold_loader_physics(physics: dict, path: str) -> None:
    """Fold the 2026.5 nested OHMIncQF and the flat STEBBS switches."""
    from ...data_model.core.physics_orthogonal import (
        fold_legacy_nested_storage_heat_qf,
    )

    try:
        storage = physics.get("storage_heat")
        if isinstance(storage, Mapping) and any(
            key in storage
            for key in ledger.known_spellings(
                "ModelPhysics", "ohm_inc_qf", own_only=True
            )
        ):
            fold_legacy_nested_storage_heat_qf(physics, "ModelPhysics")
            _log(f"[yaml-upgrade]   moved {path}.storage_heat.ohm_inc_qf -> {path}.ohm_inc_qf")
        if not _has_legacy_stebbs_switches(physics):
            return
        before = set(physics)
        with warnings.catch_warnings():
            warnings.simplefilter("ignore", DeprecationWarning)
            folded = fold_stebbs_physics(physics, "ModelPhysics", warn=False)
    except ValueError as exc:
        raise YamlUpgradeError(f"{path}: {exc}") from exc
    if folded is not physics:
        physics.clear()
        physics.update(folded)
    moved = sorted(before - set(physics))
    if moved:
        _log(f"[yaml-upgrade]   folded {', '.join(moved)} into {path}.stebbs")


def _has_legacy_stebbs_switches(physics: dict) -> bool:
    """Whether ``physics`` carries a STEBBS form older than the nested block.

    The flat switches beside ``stebbs``, a scalar ``stebbs`` master toggle,
    or an old leaf name inside the block. A current nested block (including
    its public ``parameter_source`` spelling) is left as written.
    """
    if _stebbs_flat_leaf_siblings(physics):
        return True
    block = physics.get("stebbs")
    if block is None:
        return False
    if not ledger.is_fold_block_mapping("ModelPhysics", "stebbs", block):
        return True
    return any(
        old != new and old in block for old, new in _stebbs_physics_leaf_renames()
    )


def _move_loader_control_files(control: dict, path: str) -> None:
    """Move ``forcing_file`` and ``output_file`` as the dev24 loader did."""
    old_forcing, (container, leaf) = next(
        iter(ledger.fold_targets("ModelControl").items())
    )
    if old_forcing in control:
        if container in control and not isinstance(control[container], dict):
            raise YamlUpgradeError(f"{path}.{container} must be a mapping beside {old_forcing}")
        legacy = control.pop(old_forcing)
        forcing = control.get(container)
        if isinstance(forcing, dict) and leaf in forcing:
            _advise(
                f"[yaml-upgrade]   dropped {path}.forcing_file {legacy!r}: "
                f"{path}.forcing.file is also given and wins"
            )
        else:
            if isinstance(forcing, dict):
                forcing[leaf] = legacy
            else:
                control[container] = {leaf: legacy}
            _log(f"[yaml-upgrade]   moved {path}.forcing_file -> {path}.forcing.file")
    output, old_output = ledger.spellings_of("ModelControl", "output")
    if old_output in control:
        legacy = _take_legacy_output(control, old_output)
        if output in control:
            _advise(
                f"[yaml-upgrade]   dropped {path}.output_file: {path}.output is "
                "also given and wins"
            )
        elif isinstance(legacy, dict):
            old_dir = ledger.bridge_columns("OutputControl")["dir"]
            moved = {k: v for k, v in legacy.items() if k != old_dir}
            if old_dir in legacy and "dir" not in moved:
                moved["dir"] = legacy[old_dir]
            control[output] = moved
            _log(
                f"[yaml-upgrade]   moved {path}.output_file -> {path}.output (path -> dir)"
            )
        else:
            _advise(
                f"[yaml-upgrade]   dropped {path}.output_file string {legacy!r}: "
                "it was never read; use the output: block"
            )


def _migrate_2026_6_dev24_to_2026_6_dev25(cfg: dict) -> dict:
    """Do what the 2026.6.dev24 loader did implicitly, and nothing else.

    Class by class, the old spellings its validators renamed (field renames,
    the AnOHM names, the ten-minute profile names), the 2026.5 nested
    ``storage_heat.ohm_inc_qf``, the flat STEBBS switches, the
    ``model.control.forcing_file`` / ``output_file`` shapes, and the copy of
    a site-level ``spartacus.sw_dn_direct_frac`` into ``model.physics``.
    Two spellings of one field are refused, as the loader refused them.
    Then the site-level copy is removed: from 2026.6.dev25 the direct
    fraction is written once, under ``model.physics``.
    """
    from ...data_model.core.config import SUEWSConfig

    cfg = _detached(cfg)
    if not isinstance(cfg, dict):
        return cfg
    _walk_loader_renames(cfg, SUEWSConfig, _loader_rename_tables(), "")
    cfg = _apply_spartacus_kdown_direct_fraction_move(cfg)
    return _drop_site_kdown_direct_fractions(cfg)


def _drop_site_kdown_direct_fractions(cfg: dict) -> dict:
    """Remove ``sites[*].properties.spartacus.sw_dn_direct_frac``.

    Up to 2026.6.dev24 the loader accepted the site value and then
    overwrote it with ``model.physics.sw_dn_direct_frac``, so the value a
    run used was always the one under ``model.physics``. A site value that
    differed from it was ignored; the log line says so.
    """
    sites = cfg.get("sites") if isinstance(cfg, dict) else None
    if not isinstance(sites, list):
        return cfg
    model = cfg.get("model")
    physics = model.get("physics") if isinstance(model, dict) else None
    used = None
    if isinstance(physics, dict):
        split = physics.get("kdown_split_method")
        constant = split.get("constant") if isinstance(split, dict) else None
        for holder, key in (
            (physics, "sw_dn_direct_frac"),
            (physics, "kdown_split_constant_direct_fraction"),
            (constant, "sw_dn_direct_frac"),
        ):
            if isinstance(holder, dict) and key in holder:
                used = _raw_refvalue(holder[key])
                break
    for index, site in enumerate(sites):
        properties = site.get("properties") if isinstance(site, dict) else None
        spartacus = (
            properties.get("spartacus") if isinstance(properties, dict) else None
        )
        if not isinstance(spartacus, dict) or "sw_dn_direct_frac" not in spartacus:
            continue
        dropped = _raw_refvalue(spartacus.pop("sw_dn_direct_frac"))
        note = (
            ""
            if used is None
            or _normalise_legacy_kdown_direct_fraction(dropped)
            == _normalise_legacy_kdown_direct_fraction(used)
            else f" (its value {dropped} was ignored; runs used {used})"
        )
        _log(
            f"[yaml-upgrade] removed sites[{index}].properties.spartacus."
            f"sw_dn_direct_frac: the value is set once, under "
            f"model.physics{note}"
        )
    return cfg


def _with_dev25_delta(handler):
    @wraps(handler)
    def migrate(cfg, *, migration_context=None):
        cfg = apply_migration_handler(
            handler, _detached(cfg), migration_context=migration_context
        )
        return _migrate_2026_6_dev24_to_2026_6_dev25(cfg)
    return migrate


for (_source, _target), _handler in list(_HANDLERS.items()):
    if _target == CURRENT_SCHEMA_VERSION and _source != CURRENT_SCHEMA_VERSION:
        _HANDLERS[_source, "2026.6.dev24"] = _handler
        _HANDLERS[_source, _target] = _with_dev25_delta(_handler)
_prev_same_version = _HANDLERS[CURRENT_SCHEMA_VERSION, CURRENT_SCHEMA_VERSION]
_HANDLERS["2026.6.dev24", "2026.6.dev24"] = _prev_same_version
_HANDLERS["2026.6.dev24", CURRENT_SCHEMA_VERSION] = _with_dev25_delta(
    _prev_same_version
)

_NARP_TRANS_SITE_DROP_REASON = (
    "never read by the model: the kernel only used it for NARP longwave "
    "options 4/5, which no net_radiation setting selects; removed in "
    "schema 2026.6.dev26 (gh#2651)"
)


def _drop_narp_trans_site(cfg: dict) -> dict:
    """Drop the unused ``sites[*].properties.narp_trans_site`` key (gh#2651).

    The value never reached the model (see ``_NARP_TRANS_SITE_DROP_REASON``),
    so dropping it changes no output; the log line tells the user it went.
    The input is not modified: a copy is returned when a key is dropped, so
    callers can compare before and after (``suews schema migrate`` does).
    """
    sites = cfg.get("sites") if isinstance(cfg, dict) else None
    if not isinstance(sites, list) or not any(
        isinstance(site, dict)
        and isinstance(site.get("properties"), dict)
        and "narp_trans_site" in site["properties"]
        for site in sites
    ):
        return cfg
    cfg = _detached(cfg)
    for index, site in enumerate(cfg["sites"]):
        props = site.get("properties") if isinstance(site, dict) else None
        if isinstance(props, dict):
            # Detach first: YAML anchors can make sites, or their properties,
            # share one mapping, and each site should log its own removal.
            cfg["sites"][index] = site = dict(site)
            site["properties"] = props = dict(props)
            _drop_obsolete_field(
                props,
                "narp_trans_site",
                f"sites[{index}]: {_NARP_TRANS_SITE_DROP_REASON}",
                "SiteProperties",
                f"sites[{index}].properties",
            )
    return cfg


def _clear_narp_trans_site_for_candidate(candidate: dict) -> None:
    """Silently drop ``narp_trans_site`` from a throwaway validation candidate.

    Used where an intermediate copy is validated against the current model
    before the dev26 step has run on the real result, which logs the drop.
    """
    for site in candidate.get("sites") or []:
        props = site.get("properties") if isinstance(site, dict) else None
        if isinstance(props, dict):
            props.pop("narp_trans_site", None)


def _with_narp_trans_site_drop_delta(handler):
    @wraps(handler)
    def migrate(cfg, *, migration_context=None):
        cfg = apply_migration_handler(
            handler, _detached(cfg), migration_context=migration_context
        )
        return _drop_narp_trans_site(cfg)

    return migrate


for (_source, _target), _handler in list(_HANDLERS.items()):
    if _target == CURRENT_SCHEMA_VERSION and _source != CURRENT_SCHEMA_VERSION:
        _HANDLERS[_source, "2026.6.dev25"] = _handler
        _HANDLERS[_source, _target] = _with_narp_trans_site_drop_delta(_handler)
_prev_same_version = _HANDLERS[CURRENT_SCHEMA_VERSION, CURRENT_SCHEMA_VERSION]
_HANDLERS["2026.6.dev25", "2026.6.dev25"] = _prev_same_version
_HANDLERS["2026.6.dev25", CURRENT_SCHEMA_VERSION] = _with_narp_trans_site_drop_delta(
    _prev_same_version
)
_HANDLERS[CURRENT_SCHEMA_VERSION, CURRENT_SCHEMA_VERSION] = (
    _with_narp_trans_site_drop_delta(_prev_same_version)
)

for (_source, _target), _handler in list(_HANDLERS.items()):
    if _target == CURRENT_SCHEMA_VERSION and _source != CURRENT_SCHEMA_VERSION:
        _HANDLERS[_source, "2026.6.dev26"] = _handler
_prev_same_version = _HANDLERS[CURRENT_SCHEMA_VERSION, CURRENT_SCHEMA_VERSION]
_HANDLERS["2026.6.dev26", "2026.6.dev26"] = _prev_same_version
_HANDLERS["2026.6.dev26", CURRENT_SCHEMA_VERSION] = _prev_same_version


_STEBBS_PARAMETERS_DROP_REASON = (
    "never read by the model: the kernel runs YAML building parameters "
    "identically for default and provided; retired in schema 2026.6.dev28 "
    "(gh#2694)"
)


def _drop_stebbs_parameters(cfg: dict) -> dict:
    """Drop retired ``model.physics.stebbs.parameters`` / ``parameter_source`` (gh#2694).

    STEBBS activation is controlled solely by ``model.physics.stebbs.enabled``.
    The input is not modified: a copy is returned when a key is dropped, so
    callers can compare before and after (``suews schema migrate`` does).
    Simultaneous ``parameters`` and ``parameter_source`` keys raise
    :class:`YamlSpellingClashError` via :func:`_drop_obsolete_field`.
    """
    if not isinstance(cfg, dict):
        return cfg
    model = cfg.get("model")
    physics = model.get("physics") if isinstance(model, dict) else None
    stebbs = physics.get("stebbs") if isinstance(physics, dict) else None
    if not isinstance(stebbs, dict) or (
        "value" in stebbs and set(stebbs) <= {"value", "ref"}
    ):
        return cfg
    stebbs_param_keys = ledger.known_spellings(
        "StebbsPhysics", "parameters", own_only=True
    )
    if not any(key in stebbs for key in stebbs_param_keys):
        return cfg
    cfg = _detached(cfg)
    cfg["model"] = model = dict(cfg["model"])
    model["physics"] = physics = dict(model["physics"])
    physics["stebbs"] = stebbs = dict(physics["stebbs"])
    for key in stebbs_param_keys:
        if key in stebbs:
            _drop_obsolete_field(
                stebbs,
                key,
                f"model.physics.stebbs: {_STEBBS_PARAMETERS_DROP_REASON}",
                "StebbsPhysics",
                "model.physics.stebbs",
            )
    return cfg


def _clear_stebbs_parameters_for_candidate(candidate: dict) -> None:
    """Silently drop retired ``stebbs.parameters`` / ``parameter_source`` from a throwaway candidate."""
    model = candidate.get("model") if isinstance(candidate, dict) else None
    physics = model.get("physics") if isinstance(model, dict) else None
    stebbs = physics.get("stebbs") if isinstance(physics, dict) else None
    if isinstance(stebbs, dict) and not (
        "value" in stebbs and set(stebbs) <= {"value", "ref"}
    ):
        for key in ledger.spellings_of("StebbsPhysics", "parameters", include_retired=True):
            stebbs.pop(key, None)


def _with_stebbs_parameters_drop_delta(handler):
    @wraps(handler)
    def migrate(cfg, *, migration_context=None):
        cfg = apply_migration_handler(
            handler, _detached(cfg), migration_context=migration_context
        )
        return _drop_stebbs_parameters(cfg)

    return migrate


for (_source, _target), _handler in list(_HANDLERS.items()):
    if _target == CURRENT_SCHEMA_VERSION and _source != CURRENT_SCHEMA_VERSION:
        _HANDLERS[_source, "2026.6.dev27"] = _handler
        _HANDLERS[_source, "2026.6.dev28"] = _with_stebbs_parameters_drop_delta(_handler)
        _HANDLERS[_source, _target] = _with_stebbs_parameters_drop_delta(_handler)
_prev_same_version = _HANDLERS[CURRENT_SCHEMA_VERSION, CURRENT_SCHEMA_VERSION]
_HANDLERS["2026.6.dev27", "2026.6.dev27"] = _prev_same_version
_HANDLERS["2026.6.dev27", "2026.6.dev28"] = _with_stebbs_parameters_drop_delta(
    _prev_same_version
)
_HANDLERS["2026.6.dev27", CURRENT_SCHEMA_VERSION] = _with_stebbs_parameters_drop_delta(
    _prev_same_version
)
_dev28_same = _with_stebbs_parameters_drop_delta(_prev_same_version)
_HANDLERS["2026.6.dev28", "2026.6.dev28"] = _dev28_same
_HANDLERS["2026.6.dev28", CURRENT_SCHEMA_VERSION] = _dev28_same
_HANDLERS[CURRENT_SCHEMA_VERSION, CURRENT_SCHEMA_VERSION] = _dev28_same

for (_source, _target), _handler in list(_HANDLERS.items()):
    if _target == CURRENT_SCHEMA_VERSION and _source != CURRENT_SCHEMA_VERSION:
        _HANDLERS[_source, "2026.6.dev29"] = _handler
_prev_same_version = _HANDLERS[CURRENT_SCHEMA_VERSION, CURRENT_SCHEMA_VERSION]
_HANDLERS["2026.6.dev29", "2026.6.dev29"] = _prev_same_version
_HANDLERS["2026.6.dev29", CURRENT_SCHEMA_VERSION] = _prev_same_version


# The seven land-cover surfaces, which carried the AnOHM parameters.
_LAND_COVER = frozenset({
    "PavedProperties",
    "BldgsProperties",
    "EvetrProperties",
    "DectrProperties",
    "GrassProperties",
    "BsoilProperties",
    "WaterProperties",
})


def _drop_anohm_parameters(cfg: dict) -> dict:
    """Drop the AnOHM land-cover parameters retired with AnOHM (gh#2907).

    ``ch_anohm``, ``rho_cp_anohm`` and ``k_anohm`` (and their fused legacy
    spellings) were read only by storage-heat method 3, which the kernel no
    longer has, so dropping them changes no output for a configuration that
    selects another method; each drop is logged with the ledger's reason. A
    configuration that still selects method 3 is warned here and refused at
    validation. The input is not modified: a copy is returned.
    """
    if not isinstance(cfg, dict):
        return cfg
    cfg = _detached(cfg)
    _warn_if_legacy_anohm_selected(cfg)
    # As _apply_ledger_drops, but each log line names the surface it came from.
    for cls, where, node in _ledger_containers(cfg, _LAND_COVER):
        for name, reason in ledger.retired_between(cls, "2026.6.dev29", "2026.6.dev30"):
            _drop_obsolete_field(node, name, f"{where}: {reason}", cls, where)
    return cfg


def _clear_anohm_parameters_for_candidate(candidate: dict) -> None:
    """Silently drop the retired AnOHM parameters from a throwaway candidate."""
    token = _LOG_SINK.set(([], False))
    try:
        _apply_ledger_drops(candidate, "2026.6.dev29", "2026.6.dev30", _LAND_COVER)
    finally:
        _LOG_SINK.reset(token)


def _with_anohm_drop_delta(handler):
    @wraps(handler)
    def migrate(cfg, *, migration_context=None):
        cfg = apply_migration_handler(
            handler, _detached(cfg), migration_context=migration_context
        )
        return _drop_anohm_parameters(cfg)

    return migrate


for (_source, _target), _handler in list(_HANDLERS.items()):
    if _target == CURRENT_SCHEMA_VERSION and _source != CURRENT_SCHEMA_VERSION:
        _HANDLERS[_source, _target] = _with_anohm_drop_delta(_handler)
_prev_same_version = _HANDLERS[CURRENT_SCHEMA_VERSION, CURRENT_SCHEMA_VERSION]
_HANDLERS[CURRENT_SCHEMA_VERSION, CURRENT_SCHEMA_VERSION] = _with_anohm_drop_delta(
    _prev_same_version
)


def _rename_roughness_sublayer_alias(cfg: dict) -> None:
    """Rewrite the two pre-dev31 names for method 1 on a detached document."""
    model = cfg.get("model")
    physics = model.get("physics") if isinstance(model, dict) else None
    if not isinstance(physics, dict):
        return
    entry = physics.get("roughness_sublayer")
    raw = _unwrap_scalar(entry)
    if not isinstance(raw, str) or raw.strip().lower() not in {"rst", "t19"}:
        return
    canonical = "HF08"
    if isinstance(entry, dict):
        entry["value"] = canonical
    else:
        physics["roughness_sublayer"] = canonical
    _log(
        f"[yaml-upgrade]   renamed model.physics.roughness_sublayer "
        f"{raw!r} -> {canonical!r}"
    )


def _with_hf08_delta(handler):
    @wraps(handler)
    def migrate(cfg, *, migration_context=None):
        cfg = apply_migration_handler(
            handler, _detached(cfg), migration_context=migration_context
        )
        _rename_roughness_sublayer_alias(cfg)
        return cfg

    return migrate


# Preserve historical targets. Current-labelled files must pass the current
# parser without rewriting retired selector names.
for (_source, _target), _handler in list(_HANDLERS.items()):
    if _target == CURRENT_SCHEMA_VERSION and _source != CURRENT_SCHEMA_VERSION:
        _HANDLERS[_source, "2026.6.dev30"] = _handler
        _HANDLERS[_source, _target] = _with_hf08_delta(_handler)
_prev_same_version = _HANDLERS[CURRENT_SCHEMA_VERSION, CURRENT_SCHEMA_VERSION]
_HANDLERS["2026.6.dev30", "2026.6.dev30"] = _prev_same_version
_HANDLERS["2026.6.dev30", CURRENT_SCHEMA_VERSION] = _with_hf08_delta(_prev_same_version)


# The two outdoor air temperatures that left ``properties.stebbs`` at dev32.
_MOVED_SITE_AIR_TEMPERATURES = (
    "temperature_air_annual_mean",
    "temperature_air_month_mean_diffmax",
)


# What dev31 used for ``stebbs.temperature_air_annual_mean`` when omitted.
_DEV31_ANNUAL_MEAN_DEFAULT = 10.0


def _same_number(first, second) -> bool:
    """Compare two raw scalars as the loader reads them (``"10"`` is ``10.0``)."""
    try:
        return float(first) == float(second)
    except (TypeError, ValueError):
        return first == second


def _move_site_air_temperatures(cfg: dict) -> None:
    """Move the site air temperatures out of ``stebbs`` on a detached document.

    Each value moves as written, with any ``ref`` it carries. A file that also
    gives a different value at the new place is refused, because only its author
    knows which one is meant. Of two equal values, the one with a ``ref`` stays.

    ``stebbs.deep_soil_temperature`` was a read-only copy of the annual mean
    that saved files could carry. An equal copy is dropped and a different value
    is refused, as the loader refused it.
    """
    sites = cfg.get("sites")
    for idx, site in enumerate(sites if isinstance(sites, list) else ()):
        props = site.get("properties") if isinstance(site, dict) else None
        stebbs = props.get("stebbs") if isinstance(props, dict) else None
        if not isinstance(stebbs, dict):
            continue
        where = f"sites[{idx}].properties"
        for name in _MOVED_SITE_AIR_TEMPERATURES:
            if name not in stebbs:
                continue
            old, new = f"{where}.stebbs.{name}", f"{where}.{name}"
            if name in props and not _same_number(
                _unwrap_scalar(props[name]), _unwrap_scalar(stebbs[name])
            ):
                raise YamlUpgradeError(
                    f"{old} and {new} give different values. The field moved to "
                    f"{new}: keep the value you mean there and delete {old}."
                )
            value = stebbs.pop(name)
            kept = props.get(name)
            if name not in props or (
                isinstance(value, dict)
                and value.get("ref")
                and not (isinstance(kept, dict) and kept.get("ref"))
            ):
                props[name] = value
            _log(f"[yaml-upgrade]   renamed {old!r} -> {new!r}")
        if "deep_soil_temperature" not in stebbs:
            continue
        copy = _unwrap_scalar(stebbs["deep_soil_temperature"])
        annual_mean = _unwrap_scalar(
            props.get("temperature_air_annual_mean", _DEV31_ANNUAL_MEAN_DEFAULT)
        )
        if copy is not None and not _same_number(copy, annual_mean):
            raise YamlUpgradeError(
                f"{where}.stebbs.deep_soil_temperature is not an input: the model "
                f"uses {where}.temperature_air_annual_mean, which gives "
                f"{annual_mean!r}, not {copy!r}. Set the annual mean and delete "
                "deep_soil_temperature."
            )
        del stebbs["deep_soil_temperature"]
        _log(
            f"[yaml-upgrade]   dropped '{where}.stebbs.deep_soil_temperature' "
            "(a copy of temperature_air_annual_mean)"
        )


def _with_site_air_temperature_move_delta(handler):
    @wraps(handler)
    def migrate(cfg, *, migration_context=None):
        cfg = apply_migration_handler(
            handler, _detached(cfg), migration_context=migration_context
        )
        _move_site_air_temperatures(cfg)
        return cfg

    return migrate


# As for dev31: historical targets keep their shape, and a current-labelled file
# with a field at the old place is refused, not rewritten.
for (_source, _target), _handler in list(_HANDLERS.items()):
    if _target == CURRENT_SCHEMA_VERSION and _source != CURRENT_SCHEMA_VERSION:
        _HANDLERS[_source, "2026.6.dev31"] = _handler
        _HANDLERS[_source, _target] = _with_site_air_temperature_move_delta(_handler)
_prev_same_version = _HANDLERS[CURRENT_SCHEMA_VERSION, CURRENT_SCHEMA_VERSION]
_HANDLERS["2026.6.dev31", "2026.6.dev31"] = _prev_same_version
_HANDLERS["2026.6.dev31", CURRENT_SCHEMA_VERSION] = (
    _with_site_air_temperature_move_delta(_prev_same_version)
)


def _name_option_codes(cfg: dict) -> None:
    """Write every physics option of a detached document by name (gh#2913).

    Numeric codes, and registered names other than the written form, become
    the written form of the option; a ``ref`` stays with it. A reserved code
    has no method behind it and so no name, and only the author can choose
    the option that was meant. It is reported here and stays, so the check of
    the converted document refuses it and no file is written. A number that
    was never a code goes the same way.
    """
    for surplus in surplus_option_refs(cfg):
        _log(f"[yaml-upgrade]   WARNING: {surplus}")
    for path in respell_options(cfg):
        _log(f"[yaml-upgrade]   wrote the option {path!r} by name")
    for reserved in reserved_option_codes(cfg):
        _log(f"[yaml-upgrade]   WARNING: {reserved}")


def _with_named_options_delta(handler):
    @wraps(handler)
    def migrate(cfg, *, migration_context=None):
        cfg = apply_migration_handler(
            handler, _detached(cfg), migration_context=migration_context
        )
        _name_option_codes(cfg)
        return cfg

    return migrate


# Unlike dev31 and dev32, converting a current-labelled file rewrites it too:
# the loader refuses its numeric codes and sends the user to the converter.
for (_source, _target), _handler in list(_HANDLERS.items()):
    if _target == CURRENT_SCHEMA_VERSION and _source != CURRENT_SCHEMA_VERSION:
        _HANDLERS[_source, "2026.6.dev32"] = _handler
        _HANDLERS[_source, _target] = _with_named_options_delta(_handler)
_prev_same_version = _HANDLERS[CURRENT_SCHEMA_VERSION, CURRENT_SCHEMA_VERSION]
_HANDLERS["2026.6.dev32", "2026.6.dev32"] = _prev_same_version
_HANDLERS["2026.6.dev32", CURRENT_SCHEMA_VERSION] = _with_named_options_delta(
    _prev_same_version
)
_HANDLERS[CURRENT_SCHEMA_VERSION, CURRENT_SCHEMA_VERSION] = _with_named_options_delta(
    _prev_same_version
)

# dev34 changes what an omitted roof or wall value means (gh#2933), not the
# shape of a file: every source converts as it did to dev33.
for (_source, _target), _handler in list(_HANDLERS.items()):
    if _target == CURRENT_SCHEMA_VERSION and _source != CURRENT_SCHEMA_VERSION:
        _HANDLERS[_source, "2026.6.dev33"] = _handler
for _target in ("2026.6.dev33", CURRENT_SCHEMA_VERSION):
    _HANDLERS["2026.6.dev33", _target] = _HANDLERS[
        CURRENT_SCHEMA_VERSION, CURRENT_SCHEMA_VERSION
    ]

# dev35 has no default for the values that describe a land cover. Its shape is
# that of dev34, and nothing is filled in: a file that leaves out a value which
# its run needs is refused after the conversion, and names it.
for (_source, _target), _handler in list(_HANDLERS.items()):
    if _target == CURRENT_SCHEMA_VERSION and _source != CURRENT_SCHEMA_VERSION:
        _HANDLERS[_source, "2026.6.dev34"] = _handler
for _target in ("2026.6.dev34", CURRENT_SCHEMA_VERSION):
    _HANDLERS["2026.6.dev34", _target] = _HANDLERS[
        CURRENT_SCHEMA_VERSION, CURRENT_SCHEMA_VERSION
    ]

# dev36 has no default for the values that describe the vegetation, and dev37 none
# for those of buildings, of heat, population and traffic, and of the layers of
# SPARTACUS. As for dev35, the shape stays and nothing is filled in.
for _previous in ("2026.6.dev35", "2026.6.dev36"):
    for (_source, _target), _handler in list(_HANDLERS.items()):
        if _target == CURRENT_SCHEMA_VERSION and _source != CURRENT_SCHEMA_VERSION:
            _HANDLERS[_source, _previous] = _handler
    for _target in (_previous, CURRENT_SCHEMA_VERSION):
        _HANDLERS[_previous, _target] = _HANDLERS[
            CURRENT_SCHEMA_VERSION, CURRENT_SCHEMA_VERSION
        ]


# Each version after the first dropped values without effect.
_UNUSED_VALUE_VERSIONS = (
    "2026.6.dev37",
    "2026.6.dev38",
    "2026.6.dev39",
    "2026.6.dev40",
)
# The classes that lost one.
_UNUSED_VALUE_OWNERS = _LAND_COVER | frozenset({
    "LAIParams",
    "ModelControl",
    "RoofInitialState",
    "SnowOHMCoefficients",
    "SnowParams",
    "StorageDrainParams",
    "WallInitialState",
    "WaterStorageParams",
})


def _drop_unused_values(cfg: dict, previous: str, version: str) -> None:
    """Drop the values without effect that *version* retired from a detached document.

    Each log line names the place, because fields of the same name stay on the
    surfaces that use them.
    """
    for cls, where, node in _ledger_containers(cfg, _UNUSED_VALUE_OWNERS):
        for name, reason in ledger.retired_between(cls, previous, version):
            _drop_obsolete_field(node, name, f"{where}: {reason}", cls, where)


def _with_unused_values_drop_delta(handler, previous, version):
    @wraps(handler)
    def migrate(cfg, *, migration_context=None):
        cfg = apply_migration_handler(
            handler, _detached(cfg), migration_context=migration_context
        )
        _drop_unused_values(cfg, previous, version)
        return cfg

    return migrate


# No file of the version that retired a value ever carried it, so a file already
# labelled with that version converts as before and the loader refuses it there.
for _previous, _version in pairwise(_UNUSED_VALUE_VERSIONS):
    for (_source, _target), _handler in list(_HANDLERS.items()):
        if _target == CURRENT_SCHEMA_VERSION and _source != CURRENT_SCHEMA_VERSION:
            _HANDLERS[_source, _previous] = _handler
            _HANDLERS[_source, _target] = _with_unused_values_drop_delta(
                _handler, _previous, _version
            )
    _prev_same_version = _HANDLERS[CURRENT_SCHEMA_VERSION, CURRENT_SCHEMA_VERSION]
    _HANDLERS[_previous, _previous] = _prev_same_version
    _HANDLERS[_previous, CURRENT_SCHEMA_VERSION] = _with_unused_values_drop_delta(
        _prev_same_version, _previous, _version
    )


def _propagate_2025_10_wallx1_to_roof(cfg: dict) -> dict:
    """Copy 2025.10 ``building_archetype.Wallx1`` to ``Roofx1`` when absent (gh#2742).

    In release 2025.10.15, ``Wallx1`` populated ``weighting_factor_heatcapacity_wallroof``
    for walls and roof together, and no ``Roofx1`` key existed. Copying it before
    the 2025.11 -> 2026.1 rename step preserves the historical roof weighting
    without affecting 2025.11 (2025.11.20) files or overwriting an explicit ``Roofx1``.
    """
    for arch in _walk_site_container(cfg, "building_archetype"):
        if "Wallx1" in arch and arch["Wallx1"] is not None and "Roofx1" not in arch:
            arch["Roofx1"] = _detached(arch["Wallx1"])
            _log(
                "[yaml-upgrade]   copied 2025.10 'building_archetype.Wallx1' to "
                "'Roofx1' (shared walls-and-roof heat-capacity weighting in 2025.10.15)"
            )
    return cfg


def _with_2025_10_wallx1_propagation(
    handler: Callable[..., dict],
) -> Callable[..., dict]:
    """Wrap a 2025.11 route so 2025.10 configs propagate Wallx1 to Roofx1 first."""

    def migrate(cfg: dict, *, migration_context=None) -> dict:
        return apply_migration_handler(
            handler,
            _propagate_2025_10_wallx1_to_roof(cfg),
            migration_context=migration_context,
        )

    migrate._base_handler = handler
    return migrate
# 2025.10 (the 2025.10.15 shape) has the 2025.11 layout less the fields
# 2025.11.20 added, so it takes every 2025.11 route after propagating its
# shared Wallx1 weighting to Roofx1 (gh#2742). Keep this the last
# registration in the module: a route registered for 2025.11 after it would
# not reach 2025.10, and a later block that rewraps the routes to the current
# schema would give the two labels separate wrappers of the same handler.
for (_source, _target), _handler in list(_HANDLERS.items()):
    if _source == "2025.11":
        _HANDLERS.setdefault(
            ("2025.10", _target), _with_2025_10_wallx1_propagation(_handler)
        )

# ---------------------------------------------------------------------------
# Public API
# ---------------------------------------------------------------------------


class YamlUpgradeError(RuntimeError):
    """Raised when a YAML cannot be upgraded (no handler, missing signature, ...)."""


class NoReleaseFitsError(YamlUpgradeError):
    """No candidate release fits a document; says where it departs from the closest."""

    # A file this far from every candidate was written by another release.
    LISTED = 50

    def __init__(
        self,
        reason: str,
        release: str,
        departures: list[Departure],
        ties: Sequence[str] = (),
    ):
        self.release = release
        #: Whether the file can be read as that release: no other is as close,
        #: and the file is not far from it.
        self.release_is_clear = not ties and len(departures) <= self.LISTED
        self.departures = departures[: self.LISTED]
        count = len(departures)
        places = "1 place" if count == 1 else f"{count} places"
        if count > self.LISTED:
            places += f" (the first {self.LISTED} are listed)"
        advice = (
            f"The file differs from the closest release, {release}, in {places}. "
            "If that release wrote the file, correct what is named"
        )
        self.summary = f"{reason} {advice}."
        listed = "".join(f"\n- {departure}" for departure in self.departures)
        super().__init__(f"{reason}\n{advice}:{listed}")


class YamlGraphError(GraphError, YamlUpgradeError):
    """Graph refusal at a converter boundary."""


class _UnknownMigrationVersion(YamlUpgradeError, ValueError):
    """Invalid endpoint for both the converter and SchemaMigrator APIs."""


class _YamlConstructionError(yaml.constructor.ConstructorError, YamlUpgradeError):
    """Keep the public bounded reader's construction marks for existing callers."""


class _YamlSyntaxError(yaml.YAMLError, YamlUpgradeError):
    """Let preflight defer malformed YAML to the CLI's diagnostic envelope."""


class YamlSpellingClashError(SpellingClashError, YamlUpgradeError):
    """Raised when the input YAML spells one field more than one way.

    A document holds one spelling per field (Ting Sun, 6 Dec 2026), so the
    converter refuses such a file before any step runs rather than choose
    between two values; the message names every spelling and which is old.
    """

    def __init__(self, location, clashes, *, fold_clashes=()):
        self.fold_clashes = fold_clashes
        super().__init__(location, clashes)

    def __str__(self):
        """Keep the converter specific STEBBS advice alongside the written keys."""
        message = super().__str__()
        if self.fold_clashes:
            message += "; " + _fold_messages(self.fold_clashes)
        for clash in self.clashes:
            if clash.owner == "ModelControl" and clash.field == "output":
                # File loaders and the run command need the full authored path.
                old = clash.spellings[-1].spelling
                message += f" Check settings in {clash.location}.{old} before removing it."
            if clash.owner != "ModelPhysics":
                continue
            nested = [s.spelling.startswith("stebbs.") for s in clash.spellings]
            if all(nested):
                return f"Multiple nested STEBBS physics switches. {message}"
            if any(nested):
                return f"Both nested and flat STEBBS physics switches. {message}"
        return message


def _document_schema(cfg):
    """Return the lineage the entry scan ranks spellings against.

    The reused ``0.1`` label names releases that all share the first YAML
    lineage, so the scan can rank against it without content resolution.
    """
    signature = _detect_signature(cfg) if isinstance(cfg, Mapping) else None
    if signature == "0.1":
        return _PACKAGE_TO_SCHEMA.get(_LABEL_0_1_RELEASES[0], "2025.10")
    return _resolve_package_to_schema(signature) if signature else ""


def _fold_messages(folds):
    return "; ".join(f"{path}: {error}" for path, error in folds)


def _refuse_spelling_clashes(cfg: dict) -> None:
    """Report independent ledger and fold conflicts in one refusal."""
    found = scan_entry_clashes(cfg, schema=_document_schema(cfg))
    clashes = tuple(item.ledger_clash for item in found if item.ledger_clash)
    folds = tuple((item.path, str(item.error)) for item in found if not item.ledger_clash)
    if clashes:
        raise YamlSpellingClashError(clashes[0].location, clashes, fold_clashes=folds)
    if folds:
        error = YamlUpgradeError(_fold_messages(folds))
        error.fold_clashes = folds
        raise error


_ALIAS_EXPANSION_LIMIT = MAX_REPEATED_ENTRIES


def is_invalid_yaml_error(exc: BaseException) -> bool:
    """Recognise parser errors and the duplicate-key wrapper from load_yaml_bounded."""
    return isinstance(exc, yaml.YAMLError) or (
        isinstance(exc, YamlUpgradeError) and isinstance(exc.__cause__, DuplicateKeyError)
    )


def load_yaml_bounded(text: str) -> object:
    """Check composed aliases and explicit keys before construction."""
    try:
        return load_user_yaml(text, limit=_ALIAS_EXPANSION_LIMIT)
    except DuplicateKeyError as exc:
        raise YamlUpgradeError(str(exc)) from exc
    except yaml.constructor.ConstructorError as exc:
        raise _YamlConstructionError(
            exc.context, exc.context_mark, exc.problem, exc.problem_mark, exc.note
        ) from exc
    except yaml.YAMLError as exc:
        raise _YamlSyntaxError(str(exc)) from exc
    except GraphError as exc:
        raise YamlGraphError(str(exc)) from exc
    except ValueError as exc:
        raise YamlUpgradeError(str(exc)) from exc


def decode_yaml_bytes(payload: bytes) -> str:
    """Classify UTF-8 failures at the YAML boundary, separately from forcing data."""
    try:
        return payload.decode("utf-8")
    except UnicodeDecodeError as exc:
        raise _YamlSyntaxError(str(exc)) from exc


def _load_detached(text: str | bytes) -> object:
    """Read YAML *text* into Python objects in which no two places share a node.

    ``yaml.safe_load`` gives every place a YAML alias names the same Python
    object, so a step that edits one place in place (the frontal area index
    selector, say) would also edit every other place the alias reaches. The
    document is read by :func:`load_yaml_bounded`, which refuses an alias
    bomb or a recursive alias before anything is built, then copied so each
    alias gets nodes of its own.
    """
    if isinstance(text, bytes):
        text = decode_yaml_bytes(text)
    return _detached(load_yaml_bounded(text))


_PLAIN_SCALARS = frozenset((str, bytes, int, float, bool, type(None)))


def _is_plain_unshared_tree(root: object) -> bool:
    """Return True only for an unshared dict/list tree with string keys and immutable scalars."""
    if type(root) is not dict and type(root) is not list:
        return False
    seen: set[int] = set()
    level: list[object] = [root]
    for _ in range(_MAX_DEPTH):
        pending: list[object] = []
        for node in level:
            identity = id(node)
            if identity in seen:
                return False
            seen.add(identity)
            if type(node) is dict:
                for key in node:
                    if type(key) is not str:
                        return False
                values = node.values()
            else:
                values = node
            for child in values:
                kind = type(child)
                if kind is dict or kind is list:
                    pending.append(child)
                elif kind not in _PLAIN_SCALARS:
                    return False
        if not pending:
            return True
        level = pending
    return False


def _detached(cfg: object, *, detach: bool = True) -> object:
    """Isolate all occurrences before scanning, even for frozen input.

    With ``detach=False`` an already-plain unshared dict/list tree is checked
    without copying, while proxies, shared aliases and mutable leaves are
    normalised through ``detached_copy``.
    """
    try:
        if detach or not _is_plain_unshared_tree(cfg):
            document = detached_copy(cfg, limit=_ALIAS_EXPANSION_LIMIT)
        else:
            document = cfg
        check_renderable_int_values(document)
        check_entry_label(document)
        return document
    except GraphError as exc:
        raise YamlGraphError(str(exc)) from exc
    except ValueError as exc:
        raise YamlUpgradeError(str(exc)) from exc


def _scan_view(cfg: object, label: str | None) -> object:
    """Present *cfg* to the entry scan under *label*, without version metadata."""
    if label is None or not isinstance(cfg, Mapping):
        return cfg
    view = {key: value for key, value in cfg.items() if key not in _LEGACY_VERSION_FIELDS}
    view["schema_version"] = label
    return view


_LEGACY_VERSION_FIELDS = frozenset({"version", "config_version"})


def _format_legacy_value(value: object) -> str:
    """Render a rejected legacy version value as ASCII without expanding containers."""
    if value is None or type(value) in {str, int, float, bool, bytes}:
        return ascii(value)
    return f"<{type(value).__name__}>"


def _conflicting_legacy_version_errors(cfg: Mapping) -> list[tuple[str, str]]:
    """Return ``(key, message)`` pairs when legacy keys sit beside ``schema_version``."""
    if "schema_version" not in cfg:
        return []
    return [
        (
            key,
            f"Conflicting version metadata: legacy '{key}' alongside "
            f"'schema_version'; remove '{key}' or 'schema_version'.",
        )
        for key in SIGNATURE_KEYS
        if key in _LEGACY_VERSION_FIELDS and key in cfg
    ]


def _legacy_version_metadata_errors(cfg: Mapping) -> list[tuple[str, str]]:
    """Return ``(key, message)`` pairs for invalid legacy version metadata.

    An empty list means either no legacy version keys are present or they form
    a recognised pre-0.1 dual-version signature without ``schema_version``.
    """
    conflicts = _conflicting_legacy_version_errors(cfg)
    if conflicts:
        return conflicts
    if _LEGACY_VERSION_FIELDS.isdisjoint(cfg):
        return []
    problems: list[tuple[str, str]] = []
    if "version" in cfg:
        version = cfg["version"]
        try:
            legacy = isinstance(version, str) and _PkgVersion(version) < _PkgVersion("2025.10.15")
        except _InvalidVersion:
            legacy = False
        if not legacy:
            problems.append(
                (
                    "version",
                    f"Unrecognised legacy version: {_format_legacy_value(version)}; "
                    "remove 'version' or replace it with 'schema_version'.",
                )
            )
    if "config_version" in cfg:
        config_version = cfg["config_version"]
        if not isinstance(config_version, str) or config_version != "v1.0":
            problems.append(
                (
                    "config_version",
                    "Unrecognised legacy config_version; remove 'config_version' or "
                    "replace it with 'schema_version'.",
                )
            )
    return problems


def _detect_signature(cfg: dict) -> str | None:
    """Return the raw schema signature from the YAML dict, or None if missing.

    Keep absence distinct from a resolved shape so the resolver can test
    unlabelled content against the frozen release candidates.
    """
    if not isinstance(cfg, dict):
        raise YamlUpgradeError("Configuration must be a mapping")
    for key in SIGNATURE_KEYS:
        value = cfg.get(key)
        if isinstance(value, (str, int, float)) and not isinstance(value, bool):
            try:
                signature_text(key, value)
            except ValueError as exc:
                raise YamlUpgradeError(str(exc)) from exc
    if not _LEGACY_VERSION_FIELDS.isdisjoint(cfg):
        problems = _legacy_version_metadata_errors(cfg)
        if problems:
            raise YamlUpgradeError(" ".join(message for _, message in problems))
        return "0.0"
    label = _schema_label_value(cfg.get("schema_version"))
    if label is not None and not isinstance(label, str):
        raise YamlUpgradeError("schema_version must be a string or a numeric YAML label")
    return label


def _resolve_unique_label(label, cfg, from_version):
    source = _resolve_package_to_schema(label)
    raw_label = cfg.get("schema_version")
    if (
        from_version is None
        and _is_unquoted_number(raw_label)
        and source not in SCHEMA_VERSIONS
    ):
        raise YamlUpgradeError(
            f"No migration path available from schema {label} "
            "(no SUEWS release used that schema)"
            + _unquoted_label_hint(raw_label)
        )
    return source


def _hdd_lists(document: dict):
    """Yield only explicitly supplied legacy HDD sequences."""
    sites = document.get("sites")
    if not isinstance(sites, list):
        return
    for index, site in enumerate(sites):
        states = site.get("initial_states") if isinstance(site, dict) else None
        if isinstance(states, dict):
            raw = states.get("hdd_id")
            items = _unwrap_scalar(raw)
            if isinstance(items, list):
                yield index, site, raw, items


def _valid_hdd_wrapper(raw: object) -> bool:
    """Return True when a wrapped hdd_id mapping carries no invalid Reference."""
    if not (isinstance(raw, dict) and raw.keys() <= {"value", "ref"}):
        return False
    if "ref" not in raw or raw["ref"] is None:
        return True
    from ...data_model.core.type import Reference  # ruff: ignore[import-outside-top-level]

    try:
        Reference.model_validate(raw["ref"])
    except ValueError:
        return False
    return True


def _with_bare_hdd_lists(document: dict) -> dict | None:
    """Copy a document with its wrapped HDD lists unwrapped; None without any."""
    probe = None
    for index, _, raw, items in _hdd_lists(document):
        if _valid_hdd_wrapper(raw):
            if probe is None:
                probe = _detached(document)
            probe["sites"][index]["initial_states"]["hdd_id"] = items
    return probe


def _source_matches(document: dict, label: str | None) -> list[str]:
    """Retry a failed match with bare HDD lists, leaving frozen forms intact."""
    matches = matching_releases(document, label)
    if matches:
        return matches
    probe = _with_bare_hdd_lists(document)
    return matching_releases(probe, label) if probe is not None else matches


def _identifies_lineage(document, label, lineage):
    """Check whether the writer label or unlabelled content uniquely identifies this lineage."""
    matches = _source_matches(document, label)
    return len(matches) == 1 and candidate_releases(label)[matches[0]] == lineage


def _matches_detected_lineage(cfg, signature, lineage, writers):
    """Keep a detected lineage when its text doubles as a writer label."""
    if signature is not None and signature not in writers:
        # A collapsed development label identifies its own migration route.
        return _resolve_unique_label(signature, cfg, None) == lineage
    return signature != lineage and _identifies_lineage(cfg, signature, lineage)


def resolve_document_schema(
    cfg: dict, from_version: str | None = None, *, _migrator: SchemaMigrator | None = None
) -> str:
    """Resolve a source shape, refusing absent or ambiguous content evidence.

    A release tag supplied explicitly is authoritative. Reused file labels
    and unlabelled inputs require exactly one fit against released shapes.
    """
    cfg = _detached(cfg, detach=False)
    signature = _detect_signature(cfg)
    try:
        writers = release_file_labels(required_releases=_PACKAGE_TO_SCHEMA)
    except FrozenSchemaError as exc:
        raise YamlUpgradeError(f"Cannot resolve configuration shape: {exc}") from exc
    if from_version is not None and (
        from_version in _PACKAGE_TO_SCHEMA or from_version not in writers
    ):
        lineage = _migration_endpoint(from_version, _migrator)
        if from_version in _PACKAGE_TO_SCHEMA:
            return lineage
    # A file can carry a full release tag. Passing its detected lineage
    # back to the migrator must retain that same unambiguous source.
    if signature in _PACKAGE_TO_SCHEMA and _PACKAGE_TO_SCHEMA[signature] == from_version:
        return from_version
    label = from_version if from_version is not None else signature
    explicit_lineage = from_version is not None and from_version in _PACKAGE_TO_SCHEMA.values()
    try:
        if label is not None and label not in writers:
            return _resolve_unique_label(label, cfg, from_version)
        # A returned lineage is plain text. Check the document's own evidence
        # before interpreting that text as a different release's writer label.
        if explicit_lineage and _matches_detected_lineage(cfg, signature, from_version, writers):
            return from_version
        candidates = candidate_releases(label)
        matches = _source_matches(cfg, label)
    except FrozenSchemaError as exc:
        raise YamlUpgradeError(f"Cannot resolve configuration shape: {exc}") from exc
    if len(matches) == 1:
        resolved = candidates[matches[0]]
        if not explicit_lineage or resolved == from_version:
            return resolved
        reason = (
            f"Explicit from_version names schema lineage {from_version}, but "
            f"writer-label matching selected release {matches[0]} (lineage {resolved}). "
            "Pass an authoritative release tag."
        )
        candidates = {
            tag: lineage for tag, lineage in _PACKAGE_TO_SCHEMA.items()
            if lineage == from_version
        } | candidates
    else:
        _refuse_spelling_clashes(cfg)
        # A malformed spine cannot fit any release; name the broken container.
        _check_migration_shape(cfg)
        description = "no label" if label is None else f"label {label!r}"
        outcome = "no release fits" if not matches else f"several releases fit: {', '.join(matches)}"
        reason = f"Cannot resolve configuration with {description}: {outcome}."
    reason = (
        f"{reason} Candidates: {', '.join(candidates)}. "
        "Select the source with 'suews convert -f <release tag>' or "
        "'suews schema migrate --from <release tag>'. In the "
        "library, pass "
        "the release tag as from_ver= to upgrade_yaml() or "
        "convert_soil_observation_files(), or as from_version= to "
        "SchemaMigrator.migrate()."
    )
    if matches:
        raise YamlUpgradeError(reason)
    try:
        closest = closest_departures(_with_bare_hdd_lists(cfg) or cfg, candidates)
    except FrozenSchemaError as exc:
        raise YamlUpgradeError(f"Cannot resolve configuration shape: {exc}") from exc
    raise NoReleaseFitsError(reason, *closest)


@dataclass
class CurrentSchemaDocument:
    """A document brought to the current schema in memory.

    ``source_label`` is the label converted from, or None when no
    conversion took place. ``advisories`` are the
    converter's messages that need the user's attention; routine renames are
    left out.
    """

    document: object
    source_label: Optional[str] = None
    advisories: list = field(default_factory=list)


def _is_routine_message(message: str) -> bool:
    text = message.strip()
    return text.startswith((
        "[yaml-upgrade]   renamed ",
        "[yaml-upgrade]   wrote the option ",
        "[yaml-upgrade] Applying handler",
    ))


def to_current_schema(document, *, from_ver: str | None = None) -> CurrentSchemaDocument:
    """Bring a loaded YAML mapping to the current schema, in memory.

    The one place that decides what an older document means for loading:
    every mapping route of ``SUEWSConfig`` and ``suews validate`` read labels
    through it. It runs the same conversion routes as ``suews convert``. An
    explicit from_ver release tag selects the source regardless of the file label.
    Otherwise an unlabelled document is loaded strictly as current; an explicit reused
    label requires exactly one frozen release fit. A current label is returned
    unchanged. A document labelled
    with an older schema is converted by that schema's route and stamped
    current. A label with no route, newer or unknown, raises
    ``YamlUpgradeError``: its fields cannot be assumed to mean what today's
    fields mean.
    """
    document = _detached(document)
    _refuse_spelling_clashes(_scan_view(document, from_ver))
    return _to_current_schema_unchecked(document, from_ver=from_ver)


def _to_current_schema_unchecked(
    document, *, from_ver: str | None = None
) -> CurrentSchemaDocument:
    """Convert the winners of a completed entry scan."""
    if not isinstance(document, dict) or (from_ver is None and document.get("schema_version") is None):
        return CurrentSchemaDocument(document)
    raw_label = document.get("schema_version")
    if from_ver is None and (isinstance(raw_label, bool) or not isinstance(raw_label, (str, int, float))):
        # Not a version at all: left for the loader to refuse (it is not
        # converted, and no conversion route is guessed from it).
        return CurrentSchemaDocument(document)
    raw_label = document.get("schema_version")
    label = _detect_signature(document)
    if from_ver is None and label == CURRENT_SCHEMA_VERSION:
        if _is_unquoted_number(raw_label):
            document = {**document, "schema_version": label}
        return CurrentSchemaDocument(document)
    # A ``sites`` value that is not a list is not converted: validation
    # reports it as on any other route (the conversion steps assume a list),
    # so the label's lineage is read without matching the content.
    sites = document.get("sites")
    unconverted = from_ver is None and sites is not None and not isinstance(sites, list)
    source = _document_schema(document) if unconverted else resolve_document_schema(document, from_ver)
    label = label or source
    legacy_override = from_ver is not None and not _LEGACY_VERSION_FIELDS.isdisjoint(document)
    if not legacy_override:
        if source == CURRENT_SCHEMA_VERSION and not unconverted:
            return CurrentSchemaDocument(
                _migrate_resolved_document(_detached(document), source, _scan=False)
            )
        handler = _HANDLERS.get((source, CURRENT_SCHEMA_VERSION))
        if handler is None and source != CURRENT_SCHEMA_VERSION:
            newer = _schema_sort_key(source) > _schema_sort_key(CURRENT_SCHEMA_VERSION)
            reason = (
                "it was written by a newer SUEWS; upgrade SUEWS to read it"
                if newer
                else "no SUEWS release used that schema"
            )
            raise YamlUpgradeError(
                f"schema_version {label!r} is not one this SUEWS can read ({reason}). "
                f"The current schema is {CURRENT_SCHEMA_VERSION}."
            )
        # A list whose items are not mappings cannot be converted either.
        if sites is not None and not isinstance(sites, list):
            _check_migration_shape(document)
            if raw_label is not None and not isinstance(raw_label, str):
                document = {**document, "schema_version": label}
            return CurrentSchemaDocument(document)
        if isinstance(sites, list) and not all(isinstance(s, dict) for s in sites):
            _check_migration_shape(document)
    with capture_upgrade_log() as messages:
        if legacy_override:
            # Even identity overrides must strip metadata and reload strictly.
            converted = _migrate_resolved_document(_detached(document), source, _scan=False)
        else:
            refuse_boolean_methods_since_named(document, source)
            # Ordinary loads preserve the handler's spelling-conflict advisories.
            converted = _run_migration(
                _detached(document), [((source, CURRENT_SCHEMA_VERSION), handler)]
            )
            _normalise_hdd_lists(converted)
            converted["schema_version"] = CURRENT_SCHEMA_VERSION
    return CurrentSchemaDocument(
        converted,
        source_label=label,
        advisories=[m.strip() for m in messages if not _is_routine_message(m)],
    )


def _resolve_handler_chain(
    from_schema: str, to_schema: str
) -> Iterable[tuple[tuple[str, str], Handler]]:
    """Yield handler entries covering `from_schema -> to_schema`.

    The current registry carries only an identity handler; more handlers will
    land alongside structural schema changes. For now this raises when a
    non-trivial upgrade is asked for.
    """
    if (
        from_schema == to_schema
        and to_schema in _PACKAGE_TO_SCHEMA.values()
        and to_schema != CURRENT_SCHEMA_VERSION
    ):
        return
    if from_schema == "0.0" and to_schema == CURRENT_SCHEMA_VERSION:
        # Legacy version/config_version files used the same raw checks as
        # dev30. They too can carry the old names for roughness_sublayer.
        yield (from_schema, to_schema), _HANDLERS["2026.6.dev30", to_schema]
        return
    if (from_schema, to_schema) in _HANDLERS:
        yield (from_schema, to_schema), _HANDLERS[from_schema, to_schema]
        return
    raise YamlUpgradeError(
        f"No upgrade handler registered for schema {from_schema} -> {to_schema}. "
        "Add one to src/supy/util/converter/yaml_upgrade.py (see #1304)."
    )


def _historical_label(document, source, target, signature):
    """Choose a writer when a lineage doubles as another release's label."""
    if (
        source == target
        and signature is not None
        and _identifies_lineage(document, signature, target)
    ):
        return signature

    # Prefer a real writer label that survives re-reading. An ambiguous
    # writer (such as October's 0.1) needs the direct lineage stamp instead.
    if candidate_releases(target) and _identifies_lineage(document, target, target):
        return str(target)
    labels = matching_writer_labels(document, target)
    if len(labels) == 1:
        label = next(iter(labels))
        if label not in release_file_labels() or _identifies_lineage(document, label, target):
            return label
    return str(target)


def _target_lineages(target: str) -> set[str] | None:
    """Return the allowed lineages, or None for a private handler target."""
    if target in _PACKAGE_TO_SCHEMA.values():
        return {target}
    if target in release_file_labels(required_releases=_PACKAGE_TO_SCHEMA):
        return set(candidate_releases(target).values())
    return None


def _stamp_migration_target(document, source, target, signature):
    """Check historical outputs against the requested lineage or writer label."""
    if target == CURRENT_SCHEMA_VERSION:
        document["schema_version"] = str(target)
        return

    try:
        expected = _target_lineages(target)
        document["schema_version"] = (
            _historical_label(document, source, target, signature)
            if target in _PACKAGE_TO_SCHEMA.values() else str(target)
        )
        if expected is None:
            return
        detected = resolve_document_schema(document)
    except (FrozenSchemaError, YamlUpgradeError) as exc:
        raise YamlUpgradeError(f"Cannot verify historical target {target}: {exc}") from exc
    if detected not in expected:
        raise YamlUpgradeError(
            f"Cannot write historical target {target}: the output would be "
            f"read as schema {detected}."
        )


def migrate_document(
    document: dict,
    from_schema: str,
    to_schema: str = CURRENT_SCHEMA_VERSION,
    *,
    steps: Iterable[tuple[tuple[str, str], Handler]] | None = None,
    migration_context: object = None,
    log: Callable[[str], None] | None = None,
    _migrator: SchemaMigrator | None = None,
) -> dict:
    """Resolve a writer label, schema or authoritative release before migration.

    Detach shared containers once so neither handlers nor metadata updates
    can modify the caller's document, even on an identity migration.
    This low-level transformation also accepts fragments and unsanitised
    profiles for inspection. File writers validate the complete result.
    """
    document = _detached(document)
    source = resolve_document_schema(document, from_schema, _migrator=_migrator)
    if _migrator is None and (source, to_schema) == ("0.0", "0.1"):
        # This pre-release hop is registered only on SchemaMigrator.
        _migrator = SchemaMigrator()
    return _migrate_resolved_document(
        document, source, to_schema, steps=steps, migration_context=migration_context,
        log=log, _migrator=_migrator, validate_output=False,
    )


def refuse_boolean_methods_since_named(document: dict, source: str | None = None) -> None:
    """Refuse a method given as a boolean where the file names its methods.

    From dev33 a boolean is no old code that a conversion may read (gh#3094).
    The label of *document* decides unless *source* names its schema.
    """
    if source is None:
        source = _document_schema(document)
    if _schema_sort_key(source) >= _schema_sort_key("2026.6.dev33"):
        refuse_boolean_methods(document)


def _migrate_resolved_document(
    document: dict,
    from_schema: str,
    to_schema: str = CURRENT_SCHEMA_VERSION,
    *,
    steps: Iterable[tuple[tuple[str, str], Handler]] | None = None,
    migration_context: object = None,
    log: Callable[[str], None] | None = None,
    _migrator: SchemaMigrator | None = None,
    validate_output: bool = True,
    water_use_converted: bool = False,
    _scan: bool = True,
) -> dict:
    """Apply checked steps to an owned document with a resolved source lineage.

    ``water_use_converted`` states that the caller converts ``Wuh`` in the
    paired forcing; without it, observed water use in m3 is refused.
    """
    from_schema = _migration_endpoint(from_schema, _migrator)
    to_schema = _migration_endpoint(to_schema, _migrator)
    refuse_boolean_methods_since_named(document, from_schema)
    signature = _detect_signature(document)
    # Steps can synthesise a model block on a site-only fragment. Decide
    # whether this is a complete output before applying those steps.
    sites = document.get("sites")
    complete = validate_output and isinstance(sites, list) and bool(sites) and (
        "model" in document
        or any(isinstance(site, dict) and "initial_states" in site and "properties" in site
               for site in sites)
    )
    # Version metadata is outside the field spelling ledger.
    consumed_legacy_metadata = not _LEGACY_VERSION_FIELDS.isdisjoint(document)
    for key in _LEGACY_VERSION_FIELDS:
        document.pop(key, None)
    if _scan:
        _refuse_spelling_clashes(_scan_view(document, from_schema))
    if steps is None:
        edge = from_schema, to_schema
        if _migrator is not None and edge in _migrator.migration_handlers:
            steps = [(edge, _migrator.migration_handlers[edge])]
        else:
            steps = _resolve_handler_chain(from_schema, to_schema)
    document = _run_migration(
        document,
        steps,
        migration_context=migration_context,
        water_use_converted=water_use_converted,
        log=log,
    )
    if isinstance(document, dict):
        _stamp_migration_target(document, from_schema, to_schema, signature)
        if to_schema == CURRENT_SCHEMA_VERSION:
            _validate_current_target(
                document,
                strict=complete or from_schema == "0.0" or consumed_legacy_metadata,
                written_label=_written_label(from_schema, signature),
            )
    return document


def _check_migration_shape(document):
    """Check only containers common to the historical migration routes."""
    errors = []

    def mapping(value, path):
        if isinstance(value, Mapping):
            return True
        errors.append(f"{path} must be a mapping (got {type(value).__name__})")
        return False

    if not isinstance(document, Mapping):
        raise YamlUpgradeError("root must be a mapping")
    model = document.get("model", {})
    if not isinstance(model, Mapping):
        errors.append("model must be a mapping")
    else:
        for key in ("control", "physics"):
            if key in model and not isinstance(model[key], Mapping):
                errors.append(f"model.{key} must be a mapping")
    sites = document.get("sites", [])
    if sites is None:
        errors.append("sites must be a list of mappings")
    if isinstance(sites, list):
        for index, site in enumerate(sites):
            path = f"sites[{index}]"
            if mapping(site, path):
                props = site.get("properties", {})
                if mapping(props, f"{path}.properties"):
                    # Historical surface handlers silently skip malformed land cover.
                    mapping(props.get("land_cover", {}), f"{path}.properties.land_cover")
            else:
                errors.append(f"sites must be a list of mappings (invalid {path})")
    if errors:
        raise YamlUpgradeError("; ".join(errors))


def _run_migration(
    document, steps, *, migration_context=None, water_use_converted=False, log=None
):
    """Check the detached document before a context or handler sees it."""
    _check_migration_shape(document)
    steps = list(steps)
    if steps:
        _check_water_use_unit(
            document, steps[0][0][0], steps[-1][0][1], converted=water_use_converted
        )
    # Legacy handlers iterate sites. Preserve malformed non-list values for
    # public list_type diagnostics without exposing them to those handlers.
    invalid_sites = None
    if "sites" in document and not isinstance(document["sites"], list):
        invalid_sites = document["sites"]
        document = {**document, "sites": []}
    if callable(migration_context):
        try:
            migration_context = migration_context(document)
        except (AttributeError, TypeError, KeyError, IndexError, OverflowError) as exc:
            raise YamlUpgradeError(
                f"unexpected structure while preparing migration context: {exc}"
            ) from exc
    for (step_from, step_to), handler in steps:
        name = getattr(handler, "__name__", type(handler).__name__)
        if log is not None:
            log(f"{step_from} -> {step_to}: {name}")
        try:
            document = apply_migration_handler(
                handler, document, migration_context=migration_context
            )
        except (AttributeError, TypeError, KeyError, IndexError, OverflowError) as exc:
            raise YamlUpgradeError(
                f"unexpected structure while converting {step_from} -> {step_to} ({name}): {exc}"
            ) from exc
    if invalid_sites is not None:
        document["sites"] = invalid_sites
    return document


def _yaml_values_identical(left: object, right: object) -> bool:
    """Return True when two YAML structures match in both values and scalar types."""
    if type(left) is not type(right):
        return False
    if isinstance(left, dict):
        return len(left) == len(right) and all(
            type(k_left) is type(k_right)
            and k_left == k_right
            and _yaml_values_identical(v_left, v_right)
            for (k_left, v_left), (k_right, v_right) in zip(
                left.items(), right.items(), strict=True
            )
        )
    if isinstance(left, list):
        return len(left) == len(right) and all(
            _yaml_values_identical(a, b) for a, b in zip(left, right, strict=True)
        )
    return (isinstance(left, float) and math.isnan(left) and math.isnan(right)) or (
        left == right
    )


def _normalise_hdd_lists(document: dict) -> None:
    for index, site, raw, items in _hdd_lists(document):
        if len(items) < HDD_ID.N_SLOTS:
            raise YamlUpgradeError(
                f"{_format_site_label(index, site)}: initial_states.hdd_id requires "
                f"{HDD_ID.N_SLOTS} entries (received {len(items)}). Supply all values or omit hdd_id "
                "to start from zero."
            )
        if _valid_hdd_wrapper(raw):
            site["initial_states"]["hdd_id"] = items


def _written_label(source: str, signature: str | None) -> str | None:
    """Return the label a refusal names; None when the file has the current one.

    *signature* comes from the file, not from ``--from``; ``"0.0"`` stands for
    the version keys used before ``schema_version``.
    """
    if signature == CURRENT_SCHEMA_VERSION:
        return None
    if signature == "0.0":
        return "(none)"
    return signature or f"(none; read as {source})"


def _validate_current_target(
    document: dict, *, strict: bool, written_label: str | None = None
) -> None:
    """Check supplied HDD lists even in fragments, then load complete outputs.

    *document* already carries the current label. ``written_label`` is the one
    the file has on disk, for a refusal to name (gh#3057).
    """
    _normalise_hdd_lists(document)

    if strict:
        from ...data_model.core.config import SUEWSConfig  # ruff: ignore[import-outside-top-level]

        # A current-labelled file may still carry a redundant legacy field.
        # Only discard an exact duplicate, never choose between different inputs.
        model = document.get("model")
        for section, owner, name in (
            ("control", "ModelControl", "output"),
            ("physics", "ModelPhysics", "soil_moisture"),
        ):
            block = model.get(section) if isinstance(model, dict) else None
            if not isinstance(block, dict) or name not in block:
                continue
            for old in ledger.spellings_of(owner, name)[1:]:
                if old in block and (
                    (section == "control" and isinstance(block[old], str))
                    or _yaml_values_identical(block[old], block[name])
                ):
                    del block[old]
                    _log(f"[yaml-upgrade] dropped duplicate model.{section}.{old}")
        # The caller scanned the source at entry; validate without a second scan.
        checked = _detached(document)
        if written_label is not None:
            # For an older label these two refusals add "convert the file",
            # so they run before the label is known: this is the conversion.
            SUEWSConfig._prepare_radiation_memory_input(checked)
            SUEWSConfig._prepare_continuation_state_input(checked)
            checked["_source_schema_version"] = written_label
        SUEWSConfig._from_dict_impl(checked, _entry_prepared=True)


def _dir_is_case_insensitive(directory: Path) -> bool:
    """Assume case aliases unless a read-only lookup inside the directory disproves them."""
    # The directory's own name is looked up on its parent's filesystem,
    # which may have different case rules across a mount boundary.
    with suppress(OSError), os.scandir(directory) as entries:
        for entry in entries:
            name = entry.name
            if not name.isascii() or name == name.swapcase() or entry.is_symlink():
                continue
            path = directory / name
            try:
                return os.path.samefile(path, directory / name.swapcase())
            except FileNotFoundError:
                # Only a missing alternative is evidence of distinct names.
                path.stat()
                return False
    return True


def _destination_parts(path: Path) -> tuple[Path, tuple[str, ...]]:
    """Keep the filename in the tail even if only one spelling exists."""
    resolved = path.resolve()
    ancestor = resolved.parent
    while not ancestor.is_dir() and ancestor != ancestor.parent:
        ancestor = ancestor.parent
    return ancestor, resolved.relative_to(ancestor).parts


def _same_file(left: Path, right: Path) -> bool:
    """Include hard links, resolved aliases and future Unicode or case collisions."""
    if left.exists() and right.exists() and os.path.samefile(left, right):
        return True
    left_dir, left_tail = _destination_parts(left)
    right_dir, right_tail = _destination_parts(right)
    if left_dir != right_dir and not os.path.samefile(left_dir, right_dir):
        return False
    # Even case-sensitive APFS treats canonically equivalent names as aliases.
    left_nfc = tuple(unicodedata.normalize("NFC", part) for part in left_tail)
    right_nfc = tuple(unicodedata.normalize("NFC", part) for part in right_tail)
    if left_nfc == right_nfc:
        return True
    return (
        tuple(map(str.casefold, left_nfc)) == tuple(map(str.casefold, right_nfc))
        and _dir_is_case_insensitive(left_dir.joinpath(*left_tail[:-1]))
    )


def _protect_input(input_path: Path, output_path: Path) -> None:
    if _same_file(input_path, output_path):
        raise YamlUpgradeError(f"Refusing to overwrite input file {input_path}")


def upgrade_yaml(
    input_path: str | Path,
    output_path: str | Path,
    from_ver: str | None = None,
    *,
    migration_context: SoilMigrationContext | None = None,
) -> None:
    """Upgrade a YAML configuration written for an earlier release.

    Parameters
    ----------
    input_path : str or Path
        Existing YAML to be upgraded.
    output_path : str or Path
        Destination for the upgraded YAML.
    from_ver : str, optional
        Source schema version or release tag. By default the converter reads
        the YAML's ``schema_version`` or ``version`` field. For unlabelled YAML
        it infers the source if exactly one release matches the content.
        If several releases match or none does, pass a release tag as
        ``from_ver`` (CLI ``-f <release tag>``).
    """
    input_path = Path(input_path)
    output_path = Path(output_path)
    _protect_input(input_path, output_path)

    cfg = _load_detached(input_path.read_bytes())
    if not isinstance(cfg, dict):
        raise YamlUpgradeError("root must be a mapping")

    signature = _detect_signature(cfg)
    _refuse_spelling_clashes(_scan_view(cfg, from_ver))

    if from_ver is None:
        source_schema = resolve_document_schema(cfg)
        if signature is None:
            _log(f"[yaml-upgrade] Inferred source schema from content: {source_schema}")
        else:
            _log(f"[yaml-upgrade] Detected schema version from file: {signature}")
    else:
        try:
            source_schema = resolve_document_schema(cfg, from_ver)
        except _UnknownMigrationVersion:
            if signature is not None and signature != from_ver:
                _advise(
                    f"[yaml-upgrade] WARNING: unknown --from={from_ver} "
                    f"disagrees with file signature {signature}."
                )
            raise
        if signature is not None and not _signature_agrees(signature, source_schema):
            _advise(
                f"[yaml-upgrade] WARNING: user-supplied --from={from_ver} "
                f"(schema {source_schema}) disagrees with file signature "
                f"{signature}. Respecting user override."
            )
        else:
            _log(f"[yaml-upgrade] Using user-supplied --from={from_ver}")

    target_schema = CURRENT_SCHEMA_VERSION
    _log(
        f"[yaml-upgrade] Source schema: {source_schema}  "
        f"Target schema: {target_schema}"
    )

    if source_schema == target_schema:
        _log(
            f"[yaml-upgrade] YAML already at schema {target_schema}. Writing a "
            f"cleaned copy, with every physics option by name, to {output_path}."
        )

    # The entry scan above already checked this document's spellings.
    cfg = _migrate_resolved_document(
        cfg,
        source_schema,
        target_schema,
        migration_context=migration_context,
        log=lambda step: _log(f"[yaml-upgrade] Applying handler {step}"),
        _scan=False,
    )

    output_path.parent.mkdir(parents=True, exist_ok=True)
    with output_path.open("w", encoding="utf-8") as f:
        yaml.safe_dump(cfg, f, default_flow_style=False, sort_keys=False)

    _log(f"[yaml-upgrade] Wrote upgraded YAML to {output_path}")


def upgrade_soil_observation(
    input_path: Union[str, Path], forcing_path: Union[str, Path],
    output_path: Union[str, Path], forcing_output: Union[str, Path],
    manifest_path: Union[str, Path], *, from_ver: Optional[str] = None,
    source_contract: Optional[str] = None, source_unit: Optional[str] = None,
    layer_top: Optional[float] = None, layer_depth: Optional[float] = None,
    legacy_depth_is_thickness: bool = False, drop_legacy: bool = False,
    dry_run: bool = False,
) -> dict:
    """Upgrade a coordinated YAML/forcing pair; see the file converter API."""
    from .soil_forcing import convert_soil_observation_files

    return convert_soil_observation_files(
        input_path, forcing_path, output_path, forcing_output, manifest_path,
        from_ver=from_ver, source_contract=source_contract, source_unit=source_unit,
        layer_top=layer_top, layer_depth=layer_depth,
        legacy_depth_is_thickness=legacy_depth_is_thickness,
        drop_legacy=drop_legacy, dry_run=dry_run,
    )


__all__ = [
    "CurrentSchemaDocument",
    "to_current_schema",
    "SoilMigrationContext",
    "YamlSpellingClashError",
    "YamlUpgradeError",
    "load_yaml_bounded",
    "migrate_document",
    "upgrade_yaml",
    "upgrade_soil_observation",
]


# ---------------------------------------------------------------------------
# SchemaMigrator wiring
#
# Expose the handlers through `SchemaMigrator` so `SUEWSConfig.from_yaml`
# (with future `migrate=True`) can auto-migrate before validation.
# ---------------------------------------------------------------------------


def register_with_migrator(migrator: SchemaMigrator) -> None:
    """Register this module's handlers on a `SchemaMigrator` instance."""
    for key, handler in _HANDLERS.items():
        migrator.migration_handlers.setdefault(key, handler)
