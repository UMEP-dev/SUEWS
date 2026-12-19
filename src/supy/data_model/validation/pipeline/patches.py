"""Pure scientific patch planners for Phase B validation.

Each planner inspects a read-only configuration mapping and emits a
:class:`PatchPlan` containing declarative :class:`ConfigPatch` records and
human-readable adjustment metadata. Because planners never mutate the input
mapping:

- ``--science-fixes suggest`` runs once with **zero** ``deepcopy`` calls.
- ``--science-fixes apply`` runs once and applies the exact same patch list in
  a single pass via :class:`ConfigDocument`, preserving bare scalars,
  ``RefValue`` wrappers, and ``ref`` metadata uniformly.
"""

from __future__ import annotations

import calendar
from collections.abc import Callable, Mapping, Sequence
from copy import copy
from dataclasses import dataclass, field, replace
from datetime import datetime
from functools import wraps
from itertools import groupby
import math
from typing import Any

from ...core.field_errors import InvalidFieldValue
from ...core.field_names import bridge_columns, spellings_of
from ...core.model import RCMethod
from ...core.state import SOILSTORE_DRY_START_MM
from ...core.type import (
    resolve_stebbs_shared_temp_fields,
)
from ..applicability import thaw_for_source_view
from ..core.yaml_helpers import (
    DLSCheck,
    get_ref_or_bare,
    get_stebbs_block,
    read_section,
    read_stebbs_master,
    resolve_dst_schedule,
)
from ..required_fields import STEBBS_PARAMETERISED_WALL_BULK_REQUIRED
from ..rules.hard_invariants import (
    check_land_cover_fraction_sum,
)
from ..rules.typed_view import (
    Kind,
    as_float,
    classify_entry,
    method_code,
    model_land_cover_fractions,
    model_mapping,
    read_field,
    read_selector,
    surface_fraction,
    validate_ref_tree,
)
from .document import (
    _PATH_SEQUENCES,
    ConfigDocument,
    ConfigPatch,
    MappingKey,
    _apply_verified_patches_in_place,
    _assert_no_aliased_containers,
    _copy_document_value,
    _copy_payload,
    _prepare_working_dict,
    _resolve_patch_write_metadata,
    _SequenceOverlay,
    apply_patches_in_place,
    nullify_tree_in_place,
    parse_path_tokens,
    read_raw_tokens,
    read_scalar,
    site_gridid,
    unwrap_entry,
)
from .patch_normaliser import (
    PatchConflict,
    _collect_nullifiable_token_entries,
    _normalise_group_for_replay,
    _resolve_patch_tokens,
    _strict_equal,
    _strict_hashable_key,
    _tokens_overlap,
    collect_nullifiable_values,
    detect_patch_conflicts,
    invert_patches,
    normalise_owned_patches,
)
from .style_ledger import StyleLedger

SURFACE_TYPES: tuple[str, ...] = (
    "paved",
    "bldgs",
    "evetr",
    "dectr",
    "grass",
    "bsoil",
    "water",
)

BIOGENIC_CO2_PARAMS: tuple[str, ...] = (
    *spellings_of("VegetatedSurfaceProperties", "alpha_bio_co2"),
    "alpha_enh_bioco2",
    *spellings_of("VegetatedSurfaceProperties", "beta_bio_co2"),
    "beta_enh_bioco2",
    "min_res_bioco2",
    *spellings_of("VegetatedSurfaceProperties", "theta_bio_co2"),
    "resp_a",
    "resp_b",
)

BIOGENIC_SURFACES: tuple[str, ...] = ("dectr", "evetr", "grass")

WINDOW_PARAMS_STEBBS: tuple[str, ...] = (
    "convection_coefficient_window_internal",
    "convection_coefficient_window_external",
)

WINDOW_PARAMS_ARCHETYPE: tuple[str, ...] = (
    "thickness_window",
    "conductivity_window",
    "density_window",
    "specific_heat_capacity_window",
    "emissivity_window_external",
    "emissivity_window_internal",
    "transmissivity_window_external",
    "absorptivity_window_external",
    "reflectivity_window_external",
)

WALL_PARAMS_STEBBS: tuple[str, ...] = (
    "convection_coefficient_wall_external",
    "convection_coefficient_wall_internal",
)

WALL_PARAMS_ARCHETYPE: tuple[str, ...] = (
    "emissivity_wall_external",
    "emissivity_wall_internal",
    "transmissivity_wall_external",
    "absorptivity_wall_external",
    "reflectivity_wall_external",
    "thickness_wall",
    "conductivity_wall",
    "density_wall",
    "specific_heat_capacity_wall",
)


# Fields inside ``anthropogenic_emissions.co2`` that ``suews_phys_anthro.f95``
# still consumes for anthropogenic heat flux (QF) when ``emissions`` is 1..6
# (CO2 fluxes disabled, QF active; #2363). Nullifying these breaks QF runs.
_CO2_BLOCK_QF_FIELDS_1_TO_6: frozenset[str] = frozenset({
    *spellings_of("CO2Params", "emission_heat_metabolism_min"),
    *spellings_of("CO2Params", "emission_heat_metabolism_max"),
    *spellings_of("CO2Params", "profile_human_activity_24hr"),
})
_CO2_BLOCK_QF_FIELDS_4_TO_6: frozenset[str] = frozenset({
    *spellings_of("CO2Params", "type_traffic_rate"),
    *spellings_of("CO2Params", "traffic_rate"),
    *spellings_of("CO2Params", "emission_factor_energy_vehicle"),
    *spellings_of("CO2Params", "profile_traffic_24hr"),
})


@dataclass
class PlannedAdjustment:
    """Adjustment metadata emitted alongside declarative :class:`ConfigPatch` items."""

    parameter: str
    code: str
    site_index: int | None = None
    site_gridid: Any = None
    old_value: Any = None
    new_value: Any = None
    reason: str = ""
    patches: tuple[ConfigPatch, ...] = ()
    physics: bool = False
    destructive: bool = False
    rule_id: str | None = None
    fix_kind: str = "unique"
    unit: str | None = None
    suggest_reason: str | None = None
    has_current_value: bool | None = None

    @property
    def requires_consent(self) -> bool:
        """Return True when this adjustment changes physics or nulls a whole block."""
        return self.physics or self.destructive or self.fix_kind == "multiple"


_PREVIEW_PATH_LIMIT = 5


def _summarise_path_list(
    paths: Sequence[str], *, limit: int = _PREVIEW_PATH_LIMIT
) -> str:
    """Return a concise ASCII summary of leaf paths for human-readable messages.

    Contiguous integer profile slot keys (for example ``1``..``144``) render as
    ``"slots 1-144 (144 entries)"``. Other lists render every entry up to
    *limit*, or the first *limit* entries followed by
    ``"... (<N> more; see JSON report)"``.
    """
    count = len(paths)
    if count == 0:
        return "0 parameters"
    if count > limit and all(p.isdecimal() for p in paths):
        nums = sorted(int(p) for p in paths)
        if len(set(nums)) == count and nums == list(range(nums[0], nums[0] + count)):
            return f"slots {nums[0]}-{nums[-1]} ({count} entries)"
    if count <= limit:
        return ", ".join(paths)
    preview = ", ".join(paths[:limit])
    return f"{preview}, ... ({count - limit} more; see JSON report)"


def _display_season(season: str) -> str:
    """Return the British English season label for user-facing messages."""
    return "autumn" if season == "fall" else season


def _coerce_numeric_metadata(value: Any) -> Any:
    """Coerce quoted numeric strings for typed metadata without mutating patch payloads."""
    if isinstance(value, str):
        text = value.strip()
        if not text:
            return value
        try:
            return float(text)
        except ValueError:
            return value
    if isinstance(value, (list, tuple)):
        return [_coerce_numeric_metadata(item) for item in value]
    return value


def science_write_signature(patch: ConfigPatch) -> tuple:
    """Canonical target and forward write, independent of the display text."""
    style, ref, has_ref = (
        _resolve_patch_write_metadata(patch) if patch.action == "set" else (None, None, None)
    )
    return (
        _resolve_patch_tokens(patch),
        patch.action,
        frozenset(patch.skip_keys),
        _copy_payload(patch.new_value),
        patch.replace_raw,
        patch.repack_tuples,
        patch.prune_ancestor,
        patch.default_wrapped,
        style,
        _copy_payload(ref),
        has_ref,
    )


_SITE_IDENTITY_PATHS = (
    ("gridiv",),
    ("name",),
    ("properties", "lat"),
    ("properties", "lng"),
    ("properties", "alt"),
    ("properties", "timezone"),
)


def _original_entry(data, tokens):
    missing = object()
    raw = read_raw_tokens(data, tokens, default=missing)
    return (False, None) if raw is missing else (True, _copy_document_value(data, raw))


def _site_key(data, index):
    return tuple(
        _original_entry(data, ("sites", index, *path)) for path in _SITE_IDENTITY_PATHS
    )


def _identity_bucket(value):
    """Partition candidates structurally, retaining strict equality as the arbiter."""
    if isinstance(value, Mapping):
        return frozenset(
            (_strict_hashable_key(k), _identity_bucket(v)) for k, v in value.items()
        )
    if isinstance(value, (tuple, list)):
        return type(value), tuple(map(_identity_bucket, value))
    if type(value) in {str, bytes, bool, int, float, type(None)}:
        return _strict_hashable_key(value)
    # Arrays and other non-YAML scalars may be unhashable.
    return type(value)


class SiteIdentityIndex:
    """Index one document state. Never retain a live row in a replay record."""

    def __init__(self, data):
        self.keys = []
        self.buckets = {}
        for index in range(len(_iter_sites(data))):
            key = _site_key(data, index)
            self.keys.append(key)
            self.buckets.setdefault(_identity_bucket(key), set()).add(index)

    def fork(self):
        """Share immutable row keys, keeping bucket membership independent."""
        other = copy(self)
        other.keys = self.keys.copy()
        other.buckets = {key: rows.copy() for key, rows in self.buckets.items()}
        return other

    def identity(self, index, key=None):
        """Allow a projected identity only if no other row has that exact key."""
        if not 0 <= index < len(self.keys):
            return None
        if key is None:
            key = self.keys[index]
        peers = self.buckets.get(_identity_bucket(key), ())
        if any(i != index and _strict_equal(self.keys[i], key) for i in peers):
            return None
        return key, len(self.keys) == 1

    def refresh(self, data, changed):
        """Refresh affected rows, rebuilding only across structural barriers."""
        if changed is None or len(self.keys) != len(_iter_sites(data)):
            return SiteIdentityIndex(data)
        for index in changed:
            if index >= len(self.keys):
                continue
            old = _identity_bucket(self.keys[index])
            self.buckets[old].remove(index)
            if not self.buckets[old]:
                del self.buckets[old]
            key = _site_key(data, index)
            self.keys[index] = key
            self.buckets.setdefault(_identity_bucket(key), set()).add(index)
        return self


def science_input_signature(
    data: Mapping, site_index: int | None, patches: Sequence[ConfigPatch], *,
    identities: SiteIdentityIndex | None = None,
) -> tuple:
    """Snapshot grid identity and the authored entries affected by a group.

    Preserve omission, explicit null and wrapper shape. Expand tree writes
    with the normaliser's token walker so dotted keys, list indices and
    protected QF fields have exactly the same meaning at replay.
    """
    identity = ()
    if site_index is not None:
        identity = (identities or SiteIdentityIndex(data)).identity(site_index)
    targets = []
    for patch in patches:
        tokens = _resolve_patch_tokens(patch)
        if patch.action != "nullify_tree":
            targets.append((tokens, _original_entry(data, tokens)))
            continue
        subtree = read_raw_tokens(data, tokens, default=None)
        leaves = _collect_nullifiable_token_entries(
            subtree, prefix_tokens=tokens, skip_keys=frozenset(patch.skip_keys)
        )
        # Keep null entries too. They are absent from the write list but
        # distinguish an authored null from a key added after collection.
        if isinstance(subtree, Mapping):
            subtree = {
                k: v
                for k, v in subtree.items()
                if k not in patch.skip_keys and k != "ref"
            }
        targets.append((
            tokens,
            tuple(path for path, *_ in leaves),
            _copy_document_value(data, subtree),
        ))
    return identity, tuple(targets)


@dataclass(frozen=True, eq=False)
class ScienceReplay:
    """Collection-time evidence shared by all patches of one selection."""

    replan: Callable[[Mapping], PatchPlan]
    key: tuple
    writes: tuple
    inputs: tuple

    def matches(
        self, data, fresh, group, *, planned_identity=None, identities=None,
        style_ledger: StyleLedger | None = None,
    ):
        """Check both the fresh plan and the selected patches against the original."""
        if fresh is None or not _strict_equal(self.key, science_group_key(fresh)):
            return False
        if not _strict_equal(
            self.writes, tuple(map(science_write_signature, fresh.patches))
        ):
            return False
        inputs = science_input_signature(
            data, fresh.site_index, fresh.patches, identities=identities
        )
        # Two identical ambiguous identities must never authorise one another.
        expected = (
            self.inputs
            if planned_identity is None
            else (planned_identity, self.inputs[1])
        )
        if self.inputs[0] is None or not _strict_equal(expected, inputs):
            return False
        selected = tuple(map(science_write_signature, group))
        if _strict_equal(self.writes, selected):
            return True
        # Normalisation also records explicit write styles on scalar sets.
        if not all(p.path_tokens is not None for p in group):
            return False
        expanded = _normalise_group_for_replay(fresh.patches, data, style_ledger)
        return _strict_equal(selected, tuple(map(science_write_signature, expanded)))


def science_group_key(item):
    """Identify one adjustment without relying on display text."""
    return item.rule_id, item.site_index, item.parameter


def _suggestion_paths(item):
    """Expand parameter-only suggestions using their optional site index."""
    attached = getattr(item, "patches", ())
    if attached:
        return [_resolve_patch_tokens(patch) for patch in attached]
    name = item.parameter
    if "." not in name:
        name = "building_archetype." + name
    return [("sites", item.site_index, "properties", *parse_path_tokens(name))]


def _wall_targets(item):
    """Yield site indices and paths relative to each site. None covers all sites."""
    try:
        paths = _suggestion_paths(item)
    except (AttributeError, TypeError, ValueError):
        # An unreadable path cannot rule out a write to a protected field.
        yield None, ()
        return

    for tokens in paths:
        malformed = getattr(item, "patches", ()) and any(
            not isinstance(t, (int, str, MappingKey)) or isinstance(t, bool) for t in tokens
        )
        if malformed or not tokens or tokens == ("sites",):
            yield None, ()
        elif tokens[0] == "sites":
            index = tokens[1]
            if index is not None and not isinstance(index, int):
                continue
            relative = tokens[2:]
            if not relative or (
                relative[0] == "properties"
                and (len(relative) == 1 or relative[1] in {"building_archetype", "stebbs"})
            ):
                yield index, relative


def _unsafe_wall_targets(data, suggestions):
    """Compare only sites touched by possible wall or window writes."""
    local = {}
    global_targets = []
    for item in suggestions:
        for index, target in _wall_targets(item):
            bucket = global_targets if index is None else local.setdefault(index, [])
            bucket.append((item.rule_id, target))
    if global_targets:
        candidates = enumerate(_iter_sites(data))
    elif local:
        sites = data.get("sites")
        if not isinstance(sites, Sequence):
            return
        candidates = ((i, sites[i]) for i in sorted(local) if 0 <= i < len(sites))
    else:
        return

    physics = _read_physics_mapping(data)
    active = _stebbs_enabled_state(physics) if physics is not None else None
    held = held_wall_fields(physics) if active else None
    for idx, site in candidates:
        arch = read_section(site, "properties", "building_archetype").mapping
        ratio = read_field(arch, "ratio_window_to_wall").or_none()
        for rule_id, target in (*global_targets, *local.get(idx, ())):
            cleanup = rule_id == "wwr_wall_window_cleanup"
            if active is False and rule_id == "disabled_scheme_nullification":
                continue
            for section, wall, window in (
                ("building_archetype", WALL_PARAMS_ARCHETYPE, WINDOW_PARAMS_ARCHETYPE),
                ("stebbs", WALL_PARAMS_STEBBS, WINDOW_PARAMS_STEBBS),
            ):
                for leaf in (*wall, *window):
                    if (
                        held is not None
                        and leaf not in held
                        and (not cleanup or ratio == int(leaf in wall))
                    ):
                        continue
                    if _tokens_overlap(target, ("properties", section, leaf)):
                        yield idx, site_gridid(site), leaf


def _local_write_site(patch):
    """Return the site index only for writes that cannot change any identity."""
    tokens = _resolve_patch_tokens(patch)
    if len(tokens) < 3 or tokens[0] != "sites":
        return None
    index = tokens[1]
    if type(index) is not int or index < 0:
        return None
    if any(_tokens_overlap(tokens[2:], path) for path in _SITE_IDENTITY_PATHS):
        return None
    return index


def _pinned_write_site(patch, site_count):
    """Identity edits stay local to a row even when they change its peers."""
    tokens = _resolve_patch_tokens(patch)
    if len(tokens) < 2 or tokens[0] != "sites" or ("sites",) in patch.repack_tuples:
        return None
    index = tokens[1]
    return index if type(index) is int and 0 <= index < site_count else None


def _local_suffixes(groups, site_count):
    """Link later writes to the same row in the maximal site-local tail."""
    following = {}
    suffixes = [None] * len(groups)
    for i in reversed(range(len(groups))):
        group = groups[i]
        sites = {_pinned_write_site(patch, site_count) for patch in group}
        if None in sites or len(sites) != 1:
            break
        site = next(iter(sites))
        replay = group[0].replay
        if replay is not None and replay.key[1] != site:
            break
        suffixes[i] = site, following.get(site)
        following[site] = i
    return suffixes


def _stage_site_tail(prefix, groups, suffixes, start, style_ledger):
    """Build final peers once and retain each new row for advancing the prefix.

    A pinned group can only mutate its own row. Detach that row before each
    write so later groups cannot overwrite an earlier prefix version.
    """
    rows = prefix["sites"].copy()
    final_state = {**prefix, "sites": rows}
    versions = {}
    for i in range(start, len(groups)):
        site, _ = suffixes[i]
        rows[site] = _copy_payload(rows[site])
        _apply_verified_patches_in_place(
            final_state, groups[i], style_ledger=style_ledger, alias_checked=True
        )
        versions[i] = rows[site]
    return final_state, versions


def _stage_suffix(prefix, groups, suffixes, i, style_ledger, final_state):
    """Use completed peer rows and replay only later writes on the omitted row."""
    if suffixes[i] is None:
        others = _prepare_working_dict(prefix)
        suffix = [p for later in groups[i + 1 :] for p in later]
    else:
        site, later = suffixes[i]
        row = _copy_payload(prefix["sites"][site])
        overlay = _SequenceOverlay(final_state["sites"], {site: row})
        others = {**final_state, "sites": overlay}
        suffix = []
        while later is not None:
            suffix.extend(groups[later])
            _, later = suffixes[later]
    return _apply_verified_patches_in_place(
        others, suffix, style_ledger=style_ledger, alias_checked=True
    )


def _identity_changes(group):
    """Return changed identity rows, or None for a global barrier."""
    changed = set()
    for patch in group:
        tokens = _resolve_patch_tokens(patch)
        if (
            len(tokens) < 2 or tokens[0] != "sites"
            or type(tokens[1]) is not int or tokens[1] < 0
        ):
            return None
        if _local_write_site(patch) is None:
            changed.add(tokens[1])
    return changed


def _project_timezones(prefix, groups, identities, style_ledger):
    # Timezone is both an identity field and a planned output. Project only
    # the verified seasonal correction for this site, never an unbound edit.
    # All peers still have to replan on the actual staged state.
    projected = {}
    for pos, group in enumerate(groups):
        replay = group[0].replay
        if replay is None:
            continue
        rule, index, parameter = replay.key
        if rule == "dls_timezone_fix" and parameter == "timezone":
            rows = prefix["sites"]
            overlay = _SequenceOverlay(rows, {index: _copy_payload(rows[index])})
            target = {**prefix, "sites": overlay}
            _apply_verified_patches_in_place(
                target, group, style_ledger=style_ledger, alias_checked=True
            )
            projected[index] = pos, identities.identity(index, _site_key(target, index))
    return projected


def _staged_replay_states(data, groups, *, identities, style_ledger=None):
    """Yield the state before each group and with every other write applied.

    Keep groups atomic. Starting the second check from the prefix preserves
    caller order even when a subsequent write undoes an earlier change.
    The caller separately validates the original selection against the input.
    """
    if not groups:
        return
    prefix = _prepare_working_dict(data)
    identities = identities.fork()
    projected = _project_timezones(prefix, groups, identities, style_ledger)
    site_count = len(prefix["sites"]) if isinstance(prefix.get("sites"), list) else 0
    suffixes = _local_suffixes(groups, site_count)
    final_state = other_index = previous = None
    versions = {}
    for i, group in enumerate(groups):
        replay = group[0].replay
        pos, identity = (-1, None)
        if replay is not None:
            pos, identity = projected.get(replay.key[1], (-1, None))
        if pos == i:
            identity = None
        if i:
            yield i, prefix, identity if pos < i else None, identities
        changed = _identity_changes(group)
        if i + 1 < len(groups):
            if suffixes[i] is not None and final_state is None:
                final_state, versions = _stage_site_tail(
                    prefix, groups, suffixes, i, style_ledger
                )
                other_index = SiteIdentityIndex(final_state)
                previous = set()
            others = _stage_suffix(prefix, groups, suffixes, i, style_ledger, final_state)
            # As with the prefix, consumers inspect this index before advancing.
            # Moving the omission restores the previous row and changes at most
            # one more row. Forking every bucket here would cost O(sites) per step.
            if other_index is None or previous is None or changed is None:
                other_index = SiteIdentityIndex(others)
            else:
                other_index = other_index.refresh(others, previous | changed)
            previous = changed
            yield i, others, identity, other_index
        if i in versions:
            prefix["sites"][suffixes[i][0]] = versions.pop(i)
        else:
            _apply_verified_patches_in_place(
                prefix, group, style_ledger=style_ledger, alias_checked=True
            )
        identities = identities.refresh(prefix, changed)
        if changed is None:
            # A global write can replace the entire sites list.
            count = len(prefix["sites"]) if isinstance(prefix.get("sites"), list) else 0
            if count != site_count:
                site_count = count
                suffixes = _local_suffixes(groups, site_count)


class _ReplayScope(dict):
    """One row for planning, retaining the original state for absolute paths."""

    def __init__(self, state, index, site):
        super().__init__(state, sites=[site])
        self.index = index
        self.state = state


def _replay_scope(state, group):
    """Limit site-local planners to one row without renumbering patch paths."""
    replay = group[0].replay
    if replay is None:
        return state
    index = replay.key[1]
    sites = _iter_sites(state)
    if index is None or not 0 <= index < len(sites):
        return state
    if any(_resolve_patch_tokens(p)[:2] != ("sites", index) for p in group):
        return state
    return _ReplayScope(state, index, sites[index])


def verify_science_replay(data, patches, *, style_ledger: StyleLedger | None = None):
    """Reject an entire direct batch before any guarded write can go stale."""
    groups = [list(group) for _, group in groupby(patches, key=lambda p: p.replay)]

    # The closure is shared by exactly one planner invocation, including its
    # bound arguments. Never reuse its results for a mutable staged prefix.
    originals = {}

    def check(state, group, identities, identity=None):
        replay = group[0].replay
        if replay is None:
            return
        if state is data:
            if replay.replan not in originals:
                originals[replay.replan] = {
                    science_group_key(adj): adj for adj in replay.replan(data).adjustments
                }
            fresh = originals[replay.replan].get(replay.key)
        else:
            plan = replay.replan(_replay_scope(state, group))
            fresh = next(
                (adj for adj in plan.adjustments if science_group_key(adj) == replay.key),
                None,
            )
        if (
            not replay.matches(
                state, fresh, group, planned_identity=identity, identities=identities,
                style_ledger=style_ledger,
            )
            or next(_unsafe_wall_targets(state, [fresh]), None) is not None
        ):
            raise ValueError(f"Stale science patch group at {group[0].path!r}")

    identities = SiteIdentityIndex(data)
    for group in groups:
        check(data, group, identities)
    for i, state, identity, index in _staged_replay_states(
        data, groups, identities=identities, style_ledger=style_ledger
    ):
        check(state, groups[i], index, identity)


def _guard_science_plan(planner):
    """Bind each group's original entries before it leaves the planner.

    Keep only the planner arguments (including any injected climate readers),
    never the source document. Direct patch users and collected suggestions
    therefore check the same evidence.
    """

    @wraps(planner)
    def guarded(yaml_data, *args, _identities=None, **kwargs):
        def replan(current):
            return planner(current, *args, **kwargs)

        plan = replan(yaml_data)
        if plan.adjustments and _identities is None:
            _identities = SiteIdentityIndex(yaml_data)
        for adj in plan.adjustments:
            replay = ScienceReplay(
                replan,
                science_group_key(adj),
                tuple(map(science_write_signature, adj.patches)),
                science_input_signature(
                    yaml_data.state if isinstance(yaml_data, _ReplayScope) else yaml_data,
                    adj.site_index, adj.patches, identities=_identities
                ),
            )
            adj.patches = tuple(replace(p, replay=replay) for p in adj.patches)
        plan.patches = [patch for adj in plan.adjustments for patch in adj.patches]
        return plan

    return guarded


def _patches_equal(left: ConfigPatch, right: ConfigPatch) -> bool:
    """Compare two :class:`ConfigPatch` instances safely even with NumPy array payloads."""
    return (
        left.path == right.path
        and left.action == right.action
        and left.reason == right.reason
        and left.parameter == right.parameter
        and left.site_index == right.site_index
        and left.site_gridid == right.site_gridid
        and left.source == right.source
        and left.skip_keys == right.skip_keys
        and left.default_wrapped == right.default_wrapped
        and left.had_original == right.had_original
        and left.original_style == right.original_style
        and left.original_ref == right.original_ref
        and left.path_tokens == right.path_tokens
        and left.replace_raw == right.replace_raw
        and left.created_ancestor == right.created_ancestor
        and left.tuple_ancestors == right.tuple_ancestors
        and left.repack_tuples == right.repack_tuples
        and left.prune_ancestor == right.prune_ancestor
        and left.write_style == right.write_style
        and left.write_ref == right.write_ref
        and left.write_has_ref == right.write_has_ref
        and _strict_equal(left.new_value, right.new_value)
        and _strict_equal(left.old_value, right.old_value)
        and _strict_equal(left.original_raw, right.original_raw)
    )


@dataclass
class PatchPlan:
    """Ordered collection of pure patches and their human-readable adjustment records."""

    patches: list[ConfigPatch] = field(default_factory=list)
    adjustments: list[PlannedAdjustment] = field(default_factory=list)
    _bound_patch_count: int = field(default=0, repr=False, compare=False)

    def record(self, adjustment: PlannedAdjustment, *patches: ConfigPatch) -> None:
        """Append *patches* (if provided) and bind all pending patches to *adjustment*."""
        if patches:
            self.patches.extend(patches)
        if not adjustment.patches:
            adjustment.patches = tuple(self.patches[self._bound_patch_count :])
        self._bound_patch_count = len(self.patches)
        self.adjustments.append(adjustment)

    def extend(self, other: PatchPlan) -> None:
        """Append patches and adjustments from *other* in order."""
        self.patches.extend(other.patches)
        self.adjustments.extend(other.adjustments)
        self._bound_patch_count = len(self.patches)

    def apply_to_document(self, doc: ConfigDocument) -> ConfigDocument:
        """Return a new :class:`ConfigDocument` with all patches applied once."""
        return doc.apply_patches(self.patches)

    def normalised(
        self,
        target: ConfigDocument | Mapping[str, Any],
        *,
        expand_nullify_tree: bool = True,
        drop_noops: bool = True,
        coalesce: bool = True,
    ) -> PatchPlan:
        """Return a new :class:`PatchPlan` whose patches are normalised against *target*.

        Every patch in the returned plan carries its verified original value
        (``old_value``), ``had_original``, ``original_style``, and frozen
        ``original_ref`` metadata, and each surviving :class:`PlannedAdjustment`
        is reconciled against the surviving normalised patches in the plan.
        """
        owner_by_pos: list[int | None] = [None] * len(self.patches)
        claimed: set[int] = set()
        for adj_idx, adj in enumerate(self.adjustments):
            for adj_patch in adj.patches:
                matched_pos: int | None = None
                for pos, plan_patch in enumerate(self.patches):
                    if pos not in claimed and plan_patch is adj_patch:
                        matched_pos = pos
                        break
                if matched_pos is None:
                    for pos, plan_patch in enumerate(self.patches):
                        if pos not in claimed and _patches_equal(plan_patch, adj_patch):
                            matched_pos = pos
                            break
                if matched_pos is not None:
                    owner_by_pos[matched_pos] = adj_idx
                    claimed.add(matched_pos)

        owned_norm = normalise_owned_patches(
            list(zip(owner_by_pos, self.patches)),
            target,
            expand_nullify_tree=expand_nullify_tree,
            drop_noops=drop_noops,
            coalesce=coalesce,
        )
        norm_patches = [patch for _, patch in owned_norm]
        by_owner: dict[int, list[ConfigPatch]] = {}
        for owner_idx, patch in owned_norm:
            if owner_idx is not None:
                by_owner.setdefault(owner_idx, []).append(patch)

        norm_adjustments: list[PlannedAdjustment] = []
        for adj_idx, adj in enumerate(self.adjustments):
            surviving = by_owner.get(adj_idx)
            if not surviving:
                continue
            single_set_match = (
                len(adj.patches) == 1
                and len(surviving) == 1
                and adj.patches[0].path == surviving[0].path
                and surviving[0].action == "set"
            )
            if single_set_match and not _strict_equal(
                surviving[0].old_value, adj.patches[0].old_value
            ):
                adj_old = (
                    surviving[0].old_value
                    if isinstance(adj.old_value, str)
                    else _coerce_numeric_metadata(surviving[0].old_value)
                )
            else:
                adj_old = adj.old_value
            adj_new = (
                surviving[0].new_value
                if single_set_match
                and not _strict_equal(surviving[0].new_value, adj.patches[0].new_value)
                else adj.new_value
            )
            norm_adjustments.append(
                PlannedAdjustment(
                    parameter=adj.parameter,
                    site_index=adj.site_index,
                    site_gridid=adj.site_gridid,
                    old_value=adj_old,
                    new_value=adj_new,
                    reason=adj.reason,
                    patches=tuple(surviving),
                    physics=adj.physics,
                    destructive=adj.destructive,
                    rule_id=adj.rule_id,
                    code=adj.code,
                    fix_kind=adj.fix_kind,
                    unit=adj.unit,
                    suggest_reason=adj.suggest_reason,
                    has_current_value=adj.has_current_value,
                )
            )
        return PatchPlan(
            patches=norm_patches,
            adjustments=norm_adjustments,
            _bound_patch_count=len(norm_patches),
        )

    def detect_conflicts(
        self, target: ConfigDocument | Mapping[str, Any] | None = None
    ) -> list[PatchConflict]:
        """Return any conflicting overlapping patches within this plan."""
        return detect_patch_conflicts(self.patches, target=target)

    def invert(self) -> list[ConfigPatch]:
        """Return the inverse patch list that undoes this normalised plan."""
        return invert_patches(self.patches)

    def apply_to_dict(
        self, yaml_data: Mapping[str, Any], *, in_place: bool = False
    ) -> dict[str, Any]:
        """Apply all patches to *yaml_data* (returning a single copy unless ``in_place``)."""
        if not in_place:
            if self.patches:
                _assert_no_aliased_containers(yaml_data)
            copied = _prepare_working_dict(yaml_data)
            apply_patches_in_place(copied, self.patches)
            return copied
        assert isinstance(yaml_data, dict)
        apply_patches_in_place(yaml_data, self.patches)
        return yaml_data


def collect_nullifiable_paths(
    node: Any,
    *,
    prefix: str = "",
    skip_keys: frozenset[str] = frozenset(),
    skip_at_root_only: bool = True,
) -> list[str]:
    """Display the same ordered paths that patch expansion will write."""
    return list(
        collect_nullifiable_values(
            node,
            prefix=prefix,
            skip_keys=skip_keys,
            skip_at_root_only=skip_at_root_only,
        )
    )


def get_season_from_doy(doy: int, lat: float) -> str:
    """Determine season string from day-of-year and latitude."""
    abs_lat = abs(lat)
    if abs_lat <= 10:
        return "equatorial"
    if 10 < abs_lat < 23.5:
        return "tropical"

    if lat >= 0:
        if 150 < doy < 250:
            season = "summer"
        elif 60 < doy <= 150:
            season = "spring"
        elif 250 <= doy < 335:
            season = "fall"
        else:
            season = "winter"
    elif 150 < doy < 250:
        season = "winter"
    elif 60 < doy <= 150:
        season = "fall"
    elif 250 <= doy < 335:
        season = "spring"
    else:
        season = "summer"
    return season


def get_season(start_date: str, lat: float) -> str:
    """Determine season string from ``YYYY-MM-DD`` start date and latitude."""
    try:
        start_doy = datetime.strptime(start_date, "%Y-%m-%d").timetuple().tm_yday
    except ValueError as exc:
        raise ValueError("start_date must be in YYYY-MM-DD format") from exc
    return get_season_from_doy(start_doy, lat)


def _at_target_temperature(current, average):
    """Compare mutable and frozen temperature profiles without accepting booleans."""
    return (
        isinstance(current, (list, tuple))
        and len(current) == 5
        and all(not isinstance(value, bool) and value == average for value in current)
    )


def _plan_element_temperature_patches(
    element: Mapping[str, Any],
    base_path: str,
    avg_temp: float,
) -> tuple[list[ConfigPatch], list[str]]:
    patches: list[ConfigPatch] = []
    updated_params: list[str] = []

    if "temperature" in element:
        current_temp = get_ref_or_bare(element, "temperature")
        if not _at_target_temperature(current_temp, avg_temp):
            patches.append(
                ConfigPatch(
                    path=f"{base_path}.temperature",
                    action="set",
                    new_value=[avg_temp] * 5,
                    old_value=current_temp,
                )
            )
            updated_params.append("temperature")

    if "tsfc" in element:
        current_tsfc = get_ref_or_bare(element, "tsfc")
        if current_tsfc != avg_temp:
            patches.append(
                ConfigPatch(
                    path=f"{base_path}.tsfc",
                    action="set",
                    new_value=avg_temp,
                    old_value=current_tsfc,
                )
            )
            updated_params.append("tsfc")

    if "tin" in element:
        current_tin = get_ref_or_bare(element, "tin")
        if current_tin != avg_temp:
            patches.append(
                ConfigPatch(
                    path=f"{base_path}.tin",
                    action="set",
                    new_value=avg_temp,
                    old_value=current_tin,
                )
            )
            updated_params.append("tin")

    return patches, updated_params


def _plan_stebbs_temperature_patches(
    plan: PatchPlan,
    site_idx: int,
    gid: Any,
    stebbs: Mapping[str, Any],
    lat: float,
    lng: float,
    month: int,
    avg_temp: float,
    diffmax_val: float | None,
    annual_temp: float | None,
) -> None:
    """Append STEBBS initial and climatological temperature patches for one site."""
    for key in (
        "temperature_air_outdoor_initial",
        "temperature_air_indoor_initial",
    ):
        if key not in stebbs:
            continue
        old_val = get_ref_or_bare(stebbs, key)
        if old_val != avg_temp:
            plan.patches.append(
                ConfigPatch(
                    path=f"sites[{site_idx}].properties.stebbs.{key}",
                    action="set",
                    new_value=avg_temp,
                    old_value=old_val,
                )
            )
            plan.record(
                PlannedAdjustment(
                    parameter=f"stebbs.{key}",
                    site_index=site_idx,
                    site_gridid=gid,
                    old_value=_coerce_numeric_metadata(old_val),
                    new_value=avg_temp,
                    unit="C",
                    has_current_value=True,
                    reason=(
                        "Set from CRU TS4.06 (1991-2020 normals) monthly mean for "
                        f"coordinates ({lat:.2f}, {lng:.2f}) for month {month}"
                    ),
                    physics=True,
                    rule_id="initial_state_temperatures",
                    code="initial_state.seasonal_value",
                )
            )

    if diffmax_val is not None and "temperature_air_month_mean_diffmax" in stebbs:
        key = "temperature_air_month_mean_diffmax"
        old_val = get_ref_or_bare(stebbs, key)
        if old_val != diffmax_val:
            plan.patches.append(
                ConfigPatch(
                    path=f"sites[{site_idx}].properties.stebbs.{key}",
                    action="set",
                    new_value=diffmax_val,
                    old_value=old_val,
                )
            )
            plan.record(
                PlannedAdjustment(
                    parameter=f"stebbs.{key}",
                    site_index=site_idx,
                    site_gridid=gid,
                    old_value=_coerce_numeric_metadata(old_val),
                    new_value=diffmax_val,
                    unit="C",
                    has_current_value=True,
                    reason=(
                        "Set from CRU TS4.06 (1991-2020 normals) monthly range for "
                        f"coordinates ({lat:.2f}, {lng:.2f})"
                    ),
                    physics=True,
                    rule_id="initial_state_temperatures",
                    code="initial_state.seasonal_value",
                )
            )

    if annual_temp is not None and "temperature_air_annual_mean" in stebbs:
        old_annual_val = get_ref_or_bare(stebbs, "temperature_air_annual_mean")
        if old_annual_val != annual_temp:
            plan.patches.append(
                ConfigPatch(
                    path=f"sites[{site_idx}].properties.stebbs.temperature_air_annual_mean",
                    action="set",
                    new_value=annual_temp,
                    old_value=old_annual_val,
                )
            )
            plan.record(
                PlannedAdjustment(
                    parameter="stebbs.temperature_air_annual_mean",
                    site_index=site_idx,
                    site_gridid=gid,
                    old_value=_coerce_numeric_metadata(old_annual_val),
                    new_value=annual_temp,
                    unit="C",
                    has_current_value=True,
                    reason=(
                        "Set from CRU TS4.06 (1991-2020 normals) annual mean for "
                        f"coordinates ({lat:.2f}, {lng:.2f})"
                    ),
                    physics=True,
                    rule_id="initial_state_temperatures",
                    code="initial_state.seasonal_value",
                )
            )


def _plan_roof_wall_temperature_patches(
    plan: PatchPlan,
    site_idx: int,
    gid: Any,
    initial_states: Mapping[str, Any],
    lat: float,
    lng: float,
    month: int,
    avg_temp: float,
) -> None:
    """Append roof/wall vertical-layer temperature patches for one site."""
    for array_name in ("roofs", "walls"):
        array = initial_states.get(array_name)
        if not isinstance(array, (list, tuple)):
            continue
        for element_idx, element in enumerate(array):
            if model_mapping(element) is None:
                continue
            elem_patches, updated_params = _plan_element_temperature_patches(
                element,
                f"sites[{site_idx}].initial_states.{array_name}[{element_idx}]",
                avg_temp,
            )
            if updated_params:
                plan.patches.extend(elem_patches)
                plan.record(
                    PlannedAdjustment(
                        parameter=f"initial_states.{array_name}[{element_idx}]",
                        site_index=site_idx,
                        site_gridid=gid,
                        old_value=None,
                        new_value=avg_temp,
                        unit="C",
                        has_current_value=False,
                        reason=(
                            "Set from CRU TS4.06 (1991-2020 normals) monthly mean for "
                            f"coordinates ({lat:.2f}, {lng:.2f}) for month {month}"
                        ),
                        physics=True,
                        rule_id="initial_state_temperatures",
                        code="initial_state.seasonal_value",
                    )
                )


def _iter_sites(yaml_data: Mapping[str, Any]) -> Sequence[Any]:
    """Return ``sites`` as a sequence, or ``()`` when absent, null, or non-sequence."""
    sites = yaml_data.get("sites") if model_mapping(yaml_data) is not None else None
    if isinstance(sites, _PATH_SEQUENCES):
        return sites
    return ()


def _indexed_sites(yaml_data):
    """Keep absolute patch indices even when replay plans a single row."""
    start = yaml_data.index if isinstance(yaml_data, _ReplayScope) else 0
    return enumerate(_iter_sites(yaml_data), start=start)


def _read_physics_mapping(yaml_data: Mapping[str, Any]) -> Mapping[str, Any] | None:
    """Reject unsafe controllers before a planner can apply omitted defaults."""
    physics = read_section(yaml_data, "model", "physics").or_default()
    if physics is None:
        return None
    physics = thaw_for_source_view(physics)
    master = read_stebbs_master(physics)
    if master.shape in {
        "mixed_malformed_block",
        "unreadable_legacy_scalar",
        "unreadable_nested_enabled",
    }:
        return None
    return physics


def _stebbs_enabled_state(physics: Mapping[str, Any]) -> bool | None:
    code = read_stebbs_master(physics).code
    return None if code is None else code != 0


REJECTED = object()


def _stebbs_switch(physics, key):
    block = get_stebbs_block(physics)
    if key not in block:
        return None
    entry = classify_entry(block[key])
    if key.startswith("same_") and entry.state == "null":
        return None
    raw = entry.or_none()
    code = method_code(raw, key)
    allowed = (0, 1, 2) if key in {"capacitance", "setpoint"} else (0, 1)
    if isinstance(raw, bool) and key in {"capacitance", "setpoint"}:
        return REJECTED
    return code if code in allowed else REJECTED


@_guard_science_plan
def plan_surface_temperature_patches(
    yaml_data: Mapping[str, Any],
    start_date: str,
    *,
    get_monthly_temp: Callable[[float, float, int], float | None],
    get_diffmax_temp: Callable[[float, float], float | None],
    get_annual_temp: Callable[[float, float], float | None],
) -> PatchPlan:
    """Plan climatological initial-temperature patches without mutating *yaml_data*."""
    plan = PatchPlan()
    month = datetime.strptime(start_date, "%Y-%m-%d").month
    physics = _read_physics_mapping(yaml_data)
    if physics is None:
        return plan
    stebbs_enabled = _stebbs_enabled_state(physics) is not False

    for site_idx, site in _indexed_sites(yaml_data):
        if not isinstance(site, Mapping):
            continue
        props = _site_properties(site)
        initial_states = read_section(site, "initial_states").or_default()
        if props is None or initial_states is None:
            continue
        stebbs = read_section(props, "stebbs").mapping
        gid = site_gridid(site)

        lat = as_float(read_scalar(props, "lat"), allow_bool=True)
        lng = as_float(read_scalar(props, "lng"), allow_bool=True)
        if lat is None or lng is None:
            continue

        avg_temp = get_monthly_temp(lat, lng, month)
        if avg_temp is None:
            continue

        for surface_type in SURFACE_TYPES:
            surf = initial_states.get(surface_type)
            if model_mapping(surf) is None:
                continue
            elem_patches, updated_params = _plan_element_temperature_patches(
                surf,
                f"sites[{site_idx}].initial_states.{surface_type}",
                avg_temp,
            )
            if updated_params:
                plan.patches.extend(elem_patches)
                plan.record(
                    PlannedAdjustment(
                        parameter=f"initial_states.{surface_type}",
                        site_index=site_idx,
                        site_gridid=gid,
                        old_value=None,
                        new_value=avg_temp,
                        unit="C",
                        has_current_value=False,
                        reason=(
                            "Set from CRU TS4.06 (1991-2020 normals) monthly mean for "
                            f"coordinates ({lat:.2f}, {lng:.2f}) for month {month}"
                        ),
                        physics=True,
                        rule_id="initial_state_temperatures",
                        code="initial_state.seasonal_value",
                    )
                )

        if stebbs_enabled and isinstance(stebbs, Mapping):
            diffmax_val = (
                get_diffmax_temp(lat, lng)
                if "temperature_air_month_mean_diffmax" in stebbs
                else None
            )
            annual_temp = (
                get_annual_temp(lat, lng)
                if "temperature_air_annual_mean" in stebbs
                else None
            )
            _plan_stebbs_temperature_patches(
                plan,
                site_idx,
                gid,
                stebbs,
                lat,
                lng,
                month,
                avg_temp,
                diffmax_val,
                annual_temp,
            )

        _plan_roof_wall_temperature_patches(
            plan, site_idx, gid, initial_states, lat, lng, month, avg_temp
        )

    return plan


def _site_properties(site):
    """Only plan writes through literal site and property mappings."""
    return read_section(site, "properties").or_default()


@_guard_science_plan
def plan_land_cover_fraction_patches(yaml_data: Mapping[str, Any]) -> PatchPlan:
    """Plan auto-correction patches for small floating-point ``sfr`` sum drift."""
    plan = PatchPlan()

    for site_idx, site in _indexed_sites(yaml_data):
        props = _site_properties(site)
        if props is None:
            continue
        land_cover = props.get("land_cover")
        if model_mapping(land_cover) is None or not land_cover:
            continue
        gid = site_gridid(site)

        # Judge the same total the ``land_cover`` rule and the model see,
        # including default fractions of omitted surfaces.
        fractions = {
            name: entry
            for name, entry, _ in model_land_cover_fractions(land_cover) or ()
        }
        if any(
            entry.state in {"malformed", "placeholder"} for entry in fractions.values()
        ):
            continue
        surface_fractions = {
            name: entry.value
            for name, entry in fractions.items()
            if entry.state == "value"
        }
        if not surface_fractions:
            continue

        sum_check = check_land_cover_fraction_sum(surface_fractions)
        if (
            sum_check.band != "auto_fix"
            or sum_check.max_surface is None
            or sum_check.correction is None
        ):
            continue

        max_surface = sum_check.max_surface
        old_value = surface_fractions[max_surface]
        original = fractions[max_surface]
        new_value = old_value + sum_check.correction

        plan.patches.append(
            ConfigPatch(
                path=f"sites[{site_idx}].properties.land_cover.{max_surface}.sfr",
                action="set",
                new_value=new_value,
                old_value=unwrap_entry(original.raw)
                if original.raw is not None
                else old_value,
                # A defaulted fraction is written explicitly for the first time.
                had_original=original.raw is not None,
                source="land_cover_fraction",
            )
        )
        plan.record(
            PlannedAdjustment(
                parameter=f"{max_surface}.sfr",
                site_index=site_idx,
                site_gridid=gid,
                old_value=old_value,
                new_value=new_value,
                has_current_value=original.raw is not None,
                reason=(
                    f"Auto-corrected {max_surface}.sfr to have sum from "
                    f"{sum_check.total:.6f} to 1.0 (small floating point error)"
                ),
                physics=False,
                destructive=False,
                rule_id="land_cover_fraction_fix",
                code="land_cover.fraction_drift",
            )
        )

    return plan


def _plan_disabled_stebbs_patches(
    plan: PatchPlan,
    sites: Any,
    *,
    shared_temp_fields: frozenset[str] = frozenset(),
) -> None:
    """Append nullification patches for disabled STEBBS blocks across sites."""
    from ...core.site import ArchetypeProperties  # noqa: PLC0415

    bridge_only = frozenset(ArchetypeProperties._BRIDGE_ONLY_FIELDS)
    for site_idx, site in sites:
        if not isinstance(site, Mapping):
            continue
        props = _site_properties(site)
        if props is None:
            continue
        gid = site_gridid(site)
        for block_name in ("stebbs", "building_archetype"):
            block = read_section(props, block_name).mapping
            if not block or not validate_ref_tree(block):
                continue
            # Preserve STEBBS temperature fields actively consumed by EHC
            # implicit boundaries or DyOHM deep-soil temperature (#2363).
            skip_keys = (
                bridge_only
                if block_name == "building_archetype"
                else shared_temp_fields
            )
            nullifiable = collect_nullifiable_paths(
                block,
                prefix=block_name,
                skip_keys=skip_keys,
                skip_at_root_only=True,
            )
            if not nullifiable:
                continue
            orig_values = collect_nullifiable_values(
                block,
                prefix="",
                skip_keys=skip_keys,
                skip_at_root_only=True,
            )
            plan.patches.append(
                ConfigPatch(
                    path=f"sites[{site_idx}].properties.{block_name}",
                    action="nullify_tree",
                    old_value=orig_values,
                    skip_keys=tuple(skip_keys),
                    had_original=True,
                    source="disabled_stebbs",
                )
            )
            preview = _summarise_path_list(nullifiable)
            plan.record(
                PlannedAdjustment(
                    parameter=block_name,
                    site_index=site_idx,
                    site_gridid=gid,
                    old_value=None,
                    new_value=None,
                    has_current_value=False,
                    reason=(
                        f"model.physics.stebbs.enabled is false; set "
                        f"{len(nullifiable)} related parameters to null ({preview})"
                    ),
                    suggest_reason=(
                        f"model.physics.stebbs.enabled is false; would set "
                        f"{len(nullifiable)} related parameters to null ({preview})"
                    ),
                    physics=False,
                    destructive=True,
                    rule_id="disabled_scheme_nullification",
                    code="field.unused_value",
                )
            )


def _plan_site_disabled_biogenic_patches(
    plan: PatchPlan,
    site_idx: int,
    gid: Any,
    land_cover: Mapping[str, Any],
) -> None:
    """Append nullification patches for populated biogenic CO2 fields on one site."""
    biogenic_patches: list[ConfigPatch] = []
    biogenic_surfaces_hit: list[str] = []
    paths = []
    for surface in BIOGENIC_SURFACES:
        surface_props = read_section(land_cover, surface).mapping
        if surface_props is None:
            continue
        surface_hit = False
        for param in BIOGENIC_CO2_PARAMS:
            if not validate_ref_tree(surface_props.get(param)):
                continue
            current = read_scalar(surface_props, param)
            if current is None:
                continue
            leaves = collect_nullifiable_paths(
                surface_props[param], prefix=f"land_cover.{surface}.{param}"
            )
            if not leaves:
                continue
            paths.extend(leaves)
            if isinstance(current, (Mapping, list, tuple)):
                cleared = thaw_for_source_view(current)
                nullify_tree_in_place(cleared)
            else:
                cleared = None
            surface_hit = True
            biogenic_patches.append(
                ConfigPatch(
                    path=f"sites[{site_idx}].properties.land_cover.{surface}.{param}",
                    action="set",
                    new_value=cleared,
                    old_value=current,
                )
            )
        if surface_hit:
            biogenic_surfaces_hit.append(surface)
    if not biogenic_patches:
        return
    plan.patches.extend(biogenic_patches)
    preview = _summarise_path_list(paths)
    if biogenic_surfaces_hit == ["dectr"]:
        bio_param = "land_cover.dectr.biogenic_params"
        bio_reason = (
            f"model.physics.emissions has CO2 disabled; set {len(paths)} "
            f"dectr biogenic parameters to null ({preview})"
        )
        bio_suggest_reason = (
            f"model.physics.emissions has CO2 disabled; would set {len(paths)} "
            f"dectr biogenic parameters to null ({preview})"
        )
    else:
        surf_label = ", ".join(biogenic_surfaces_hit)
        bio_param = f"land_cover.{biogenic_surfaces_hit[0]}.biogenic_params"
        bio_reason = (
            f"model.physics.emissions has CO2 disabled; set {len(paths)} "
            f"biogenic parameters on {surf_label} to null ({preview})"
        )
        bio_suggest_reason = (
            f"model.physics.emissions has CO2 disabled; would set {len(paths)} "
            f"biogenic parameters on {surf_label} to null ({preview})"
        )
    plan.record(
        PlannedAdjustment(
            parameter=bio_param,
            site_index=site_idx,
            site_gridid=gid,
            old_value=None,
            new_value=None,
            has_current_value=False,
            reason=bio_reason,
            suggest_reason=bio_suggest_reason,
            physics=False,
            destructive=True,
            rule_id="disabled_scheme_nullification",
            code="field.unused_value",
        )
    )


def _co2_block_qf_skip_keys(emissions_code: int | None) -> frozenset[str]:
    """Return ``anthropogenic_emissions.co2`` keys consumed by QF for ``emissions`` 1..6.

    ``suews_phys_anthro.f95`` executes QF calculations for ``emissions`` 1..6
    even though CO2 fluxes are disabled:
    - 1..6 read metabolic heat and human-activity profile parameters;
    - 4..6 also read traffic rate, vehicle energy factor, traffic units, and
      traffic profile parameters.
    Observed QF (``0``) and STEBBS anthropogenic heat (``7``) read none of
    them, so every key may be nullified.
    """
    if emissions_code is None or emissions_code == 0:
        return frozenset()
    if emissions_code in (1, 2, 3):
        return _CO2_BLOCK_QF_FIELDS_1_TO_6
    if emissions_code in (4, 5, 6):
        return _CO2_BLOCK_QF_FIELDS_1_TO_6 | _CO2_BLOCK_QF_FIELDS_4_TO_6
    return frozenset()


def _plan_disabled_co2_patches(
    plan: PatchPlan,
    sites: Any,
    *,
    emissions_code: int | None = 0,
) -> None:
    """Append nullification patches for disabled CO2 and biogenic blocks.

    For ``emissions`` in ``1..6``, preserves the QF-consumed fields inside
    ``anthropogenic_emissions.co2`` that ``suews_phys_anthro.f95`` still reads
    (#2363).
    """
    co2_skip_keys = _co2_block_qf_skip_keys(emissions_code)
    for site_idx, site in sites:
        if not isinstance(site, Mapping):
            continue
        props = _site_properties(site)
        if props is None:
            continue
        gid = site_gridid(site)
        co2_block = read_section(props, "anthropogenic_emissions", "co2").mapping
        if co2_block and validate_ref_tree(co2_block):
            orig_values = collect_nullifiable_values(co2_block, skip_keys=co2_skip_keys)
            if orig_values:
                nullifiable = list(orig_values)
                plan.patches.append(
                    ConfigPatch(
                        path=f"sites[{site_idx}].properties.anthropogenic_emissions.co2",
                        action="nullify_tree",
                        old_value=orig_values,
                        skip_keys=tuple(co2_skip_keys),
                        had_original=True,
                        source="disabled_co2",
                    )
                )
                preview = _summarise_path_list(nullifiable)
                plan.record(
                    PlannedAdjustment(
                        parameter="anthropogenic_emissions.co2",
                        site_index=site_idx,
                        site_gridid=gid,
                        old_value=None,
                        new_value=None,
                        has_current_value=False,
                        reason=(
                            f"model.physics.emissions has CO2 disabled; set "
                            f"{len(nullifiable)} related parameters to null ({preview})"
                        ),
                        suggest_reason=(
                            f"model.physics.emissions has CO2 disabled; would set "
                            f"{len(nullifiable)} related parameters to null ({preview})"
                        ),
                        physics=False,
                        destructive=True,
                        rule_id="disabled_scheme_nullification",
                        code="field.unused_value",
                    )
                )

        land_cover = read_section(props, "land_cover").mapping
        if land_cover is not None:
            _plan_site_disabled_biogenic_patches(plan, site_idx, gid, land_cover)


@_guard_science_plan
def plan_model_dependent_nullification_patches(
    yaml_data: Mapping[str, Any],
) -> PatchPlan:
    """Plan nullification patches for disabled STEBBS and CO2 options without copying."""
    plan = PatchPlan()
    physics = read_section(yaml_data, "model", "physics").or_default()
    if physics is None:
        return plan
    physics = thaw_for_source_view(physics)
    # A malformed block cannot authorise inferred defaults. An explicit
    # emissions selector remains independent of the STEBBS block.
    if (
        "emissions" not in physics
        and read_stebbs_master(physics).shape == "mixed_malformed_block"
    ):
        return plan
    emissions_code = read_selector(physics, "emissions", 2)
    storage = read_selector(physics, "storage_heat", 1)
    # Only EHC uses the coupling switch to determine shared STEBBS fields.
    if (
        _stebbs_enabled_state(physics) is False
        and storage is not None
        and (storage != 5 or read_selector(physics, "ehc_surface_coupling", 1) is not None)
    ):
        shared_temps = resolve_stebbs_shared_temp_fields(physics)
        _plan_disabled_stebbs_patches(
            plan, _indexed_sites(yaml_data), shared_temp_fields=shared_temps
        )

    if emissions_code in range(8):
        _plan_disabled_co2_patches(
            plan, _indexed_sites(yaml_data), emissions_code=emissions_code
        )

    return plan


def _classify_doy_entry(
    section: Mapping[str, Any],
    key: str,
    max_dls_doy: int,
    coerce_doy: Callable[[Any, str], int],
) -> tuple[str, int | None]:
    entry = classify_entry(section.get(key))
    if entry.state == "malformed":
        return "invalid", None
    raw = entry.or_none()
    if raw is None:
        return "absent", None
    try:
        val = coerce_doy(raw, key)
    except ValueError:
        return "invalid", None
    return ("valid", val) if 1 <= val <= max_dls_doy else ("invalid", None)


def _plan_site_seasonal_lai_patches(
    plan: PatchPlan,
    site_idx: int,
    gid: Any,
    land_cover: Any,
    initial_states: Mapping[str, Any],
    season: str,
) -> None:
    """Append seasonal deciduous-tree LAI patch for one site."""
    dectr = read_section(land_cover, "dectr").or_default()
    if not isinstance(dectr, Mapping) or not dectr:
        return
    sfr = surface_fraction(dectr)
    if sfr is None or sfr <= 0:
        return
    lai = read_section(dectr, "lai").or_default()
    if lai is None:
        return
    laimin = read_field(
        lai, "lai_min", default=lai.get(bridge_columns("LAIParams")["lai_min"])
    ).or_none()
    laimax = read_field(
        lai, "lai_max", default=lai.get(bridge_columns("LAIParams")["lai_max"])
    ).or_none()
    if laimin is None or laimax is None:
        return

    if season == "winter":
        lai_val = laimin
    elif season in ("spring", "fall"):
        lai_val = (laimax + laimin) / 2
    else:
        lai_val = laimax

    dectr_state = read_section(initial_states, "dectr").or_default()
    if dectr_state is None:
        return
    lai_field = read_field(dectr_state, "lai_id", Kind.FLOAT)
    if lai_field.state == "malformed":
        return
    had_original = "lai_id" in dectr_state
    current_lai = read_scalar(dectr_state, "lai_id")
    typed_lai = lai_field.or_none()
    if current_lai != lai_val:
        plan.patches.append(
            ConfigPatch(
                path=f"sites[{site_idx}].initial_states.dectr.lai_id",
                action="set",
                new_value=lai_val,
                old_value=current_lai,
                had_original=had_original,
            )
        )
        season_label = _display_season(season)
        plan.record(
            PlannedAdjustment(
                parameter="dectr.lai_id",
                site_index=site_idx,
                site_gridid=gid,
                old_value=typed_lai,
                new_value=lai_val,
                unit="m2 m-2",
                has_current_value=had_original,
                reason=(
                    f"Set seasonal LAI for {season_label} "
                    f"(laimin={laimin}, laimax={laimax})"
                ),
                physics=True,
                rule_id="seasonal_lai_albedo",
                code="initial_state.seasonal_value",
            )
        )


def _plan_site_seasonal_albedo_patches(
    plan: PatchPlan,
    site_idx: int,
    gid: Any,
    land_cover: Any,
    initial_states: Mapping[str, Any],
    season: str,
) -> None:
    """Append seasonal vegetation albedo patches for one site."""
    if not isinstance(land_cover, Mapping):
        return
    for surf_key, label in (
        ("grass", "grass"),
        ("dectr", "deciduous trees"),
        ("evetr", "evergreen trees"),
    ):
        surf_props = read_section(land_cover, surf_key).or_default()
        if not isinstance(surf_props, Mapping):
            continue
        sfr_val = surface_fraction(surf_props)
        if sfr_val is None or sfr_val <= 0:
            continue
        surf_state = read_section(initial_states, surf_key).or_default()
        if not isinstance(surf_state, Mapping):
            continue
        alb_min = read_field(surf_props, "alb_min").or_none()
        alb_max = read_field(surf_props, "alb_max").or_none()
        alb = read_field(surf_state, "alb_id")
        if alb.state == "malformed":
            continue
        alb_id_val = alb.or_none()
        if alb_min is None or alb_max is None:
            continue
        if season in ("summer", "tropical", "equatorial"):
            target = alb_min if surf_key == "grass" else alb_max
        elif season == "winter":
            target = alb_max if surf_key == "grass" else alb_min
        else:
            if alb_id_val is None:
                continue
            target = 0.5 * (alb_min + alb_max)
        if alb_id_val is not None and math.isclose(alb_id_val, target):
            continue
        had_original = "alb_id" in surf_state
        plan.patches.append(
            ConfigPatch(
                path=f"sites[{site_idx}].initial_states.{surf_key}.alb_id",
                action="set",
                new_value=target,
                old_value=alb_id_val,
                had_original=had_original,
            )
        )
        season_label = _display_season(season)
        plan.record(
            PlannedAdjustment(
                parameter=f"{surf_key}.alb_id",
                site_index=site_idx,
                site_gridid=gid,
                old_value=alb_id_val,
                new_value=target,
                has_current_value=had_original,
                reason=(
                    f"Set seasonal albedo for {season_label} on {label} "
                    "based on (alb_min, alb_max)"
                ),
                physics=True,
                rule_id="seasonal_lai_albedo",
                code="initial_state.seasonal_value",
            )
        )


def _plan_site_dls_and_tz_patches(
    plan: PatchPlan,
    site_idx: int,
    gid: Any,
    props: Mapping[str, Any],
    lat: float,
    lng: float,
    model_year: int,
    dls_cls: type,
) -> None:
    """Append DST transition and timezone offset patches for one site."""
    dls = dls_cls(lat=lat, lng=lng, year=model_year)
    schedule = resolve_dst_schedule(dls)
    start_dls = schedule.start
    end_dls = schedule.end
    tz_offset = schedule.utc_offset_hours

    anthro_emissions = read_section(props, "anthropogenic_emissions").or_default()
    if (
        isinstance(anthro_emissions, Mapping)
        and anthro_emissions
        and schedule.scan_complete
        and not schedule.has_multiple_periods
        and not schedule.has_non_hourly_dst
        and (start_dls is not None or end_dls is not None)
    ):
        from ...core.human_activity import coerce_integer_doy_scalar  # noqa: PLC0415

        max_dls_doy = (
            366 if (model_year is None or calendar.isleap(model_year)) else 365
        )
        s_state, current_startdls = _classify_doy_entry(
            anthro_emissions, "startdls", max_dls_doy, coerce_integer_doy_scalar
        )
        e_state, current_enddls = _classify_doy_entry(
            anthro_emissions, "enddls", max_dls_doy, coerce_integer_doy_scalar
        )
        if s_state == "valid" and e_state == "absent" and end_dls is not None:
            dls_pairs: tuple[tuple[str, Any, Any, str], ...] = (
                ("enddls", current_enddls, end_dls, "end"),
            )
        elif s_state == "absent" and e_state == "valid" and start_dls is not None:
            dls_pairs = (("startdls", current_startdls, start_dls, "start"),)
        else:
            # Preserve a fully specified DST pair (valid startdls + valid enddls)
            # as well as disabled or invalid pairs (#2348 / #2362 Stack 2 h).
            dls_pairs = ()

        for key, current_val, new_val, label in dls_pairs:
            if current_val != new_val:
                had_original = key in anthro_emissions
                plan.patches.append(
                    ConfigPatch(
                        path=f"sites[{site_idx}].properties.anthropogenic_emissions.{key}",
                        action="set",
                        new_value=new_val,
                        old_value=current_val,
                        had_original=had_original,
                    )
                )
                plan.record(
                    PlannedAdjustment(
                        parameter=f"anthropogenic_emissions.{key}",
                        site_index=site_idx,
                        site_gridid=gid,
                        old_value=current_val,
                        new_value=new_val,
                        unit="DOY",
                        has_current_value=had_original,
                        reason=(
                            f"Calculated DLS {label} for coordinates "
                            f"({lat:.2f}, {lng:.2f})"
                        ),
                        physics=True,
                        rule_id="dls_timezone_fix",
                        # One of startdls/enddls is absent; the other is set.
                        code="field.omitted",
                    )
                )

    tz_field = read_field(props, "timezone")
    if tz_offset is not None and tz_field.state != "malformed":
        had_original = "timezone" in props
        current_timezone = read_scalar(props, "timezone")
        typed_timezone = tz_field.or_none()
        if current_timezone != tz_offset:
            plan.patches.append(
                ConfigPatch(
                    path=f"sites[{site_idx}].properties.timezone",
                    action="set",
                    new_value=tz_offset,
                    old_value=current_timezone,
                    had_original=had_original,
                )
            )
            plan.record(
                PlannedAdjustment(
                    parameter="timezone",
                    site_index=site_idx,
                    site_gridid=gid,
                    old_value=typed_timezone,
                    new_value=tz_offset,
                    unit="h",
                    has_current_value=had_original,
                    reason=(
                        f"Calculated timezone offset for coordinates "
                        f"({lat:.2f}, {lng:.2f})"
                    ),
                    physics=True,
                    rule_id="dls_timezone_fix",
                    # Absent or null: the validator supplies it; a supplied
                    # offset that differs is a mismatch with the site.
                    code=(
                        "field.omitted"
                        if current_timezone is None
                        else "geography.timezone_mismatch"
                    ),
                )
            )


@_guard_science_plan
def plan_seasonal_patches(
    yaml_data: Mapping[str, Any],
    start_date: str,
    model_year: int,
    *,
    dls_cls: type = DLSCheck,
) -> PatchPlan:
    """Plan seasonal LAI, snowalb, vegetation albedo, DLS, and timezone patches."""
    plan = PatchPlan()
    # Validate start_date once up front so malformed dates surface as errors
    # rather than silently skipping every site.
    datetime.strptime(start_date, "%Y-%m-%d")

    for site_idx, site in _indexed_sites(yaml_data):
        if not isinstance(site, Mapping):
            continue
        props = _site_properties(site)
        initial_states = read_section(site, "initial_states").or_default()
        if props is None or initial_states is None:
            continue
        gid = site_gridid(site)

        lat = read_field(props, "lat", Kind.FLOAT).or_none()
        lng = read_field(props, "lng", Kind.FLOAT).or_none()
        if lat is None:
            continue

        season = get_season(start_date, lat)

        if (
            season in ("summer", "tropical", "equatorial")
            and "snowalb" in initial_states
            and classify_entry(initial_states.get("snowalb")).state in {"value", "null"}
        ):
            current_snowalb = read_scalar(initial_states, "snowalb")
            plan.patches.append(
                ConfigPatch(
                    path=f"sites[{site_idx}].initial_states.snowalb",
                    action="delete",
                    old_value=current_snowalb,
                )
            )
            season_label = _display_season(season)
            plan.record(
                PlannedAdjustment(
                    parameter="snowalb",
                    site_index=site_idx,
                    site_gridid=gid,
                    old_value=_coerce_numeric_metadata(current_snowalb),
                    new_value=None,
                    has_current_value=True,
                    reason=f"Removed for {season_label} season (no snow expected)",
                    suggest_reason=(
                        f"Would remove for {season_label} season (no snow expected)"
                    ),
                    physics=True,
                    destructive=True,
                    rule_id="seasonal_lai_albedo",
                    code="initial_state.seasonal_value",
                )
            )

        land_cover = read_section(props, "land_cover").or_default()
        _plan_site_seasonal_lai_patches(
            plan, site_idx, gid, land_cover, initial_states, season
        )
        _plan_site_seasonal_albedo_patches(
            plan, site_idx, gid, land_cover, initial_states, season
        )
        if lng is not None:
            _plan_site_dls_and_tz_patches(
                plan, site_idx, gid, props, lat, lng, model_year, dls_cls
            )

    return plan


@_guard_science_plan
def plan_rcmethod_patches(yaml_data: Mapping[str, Any]) -> PatchPlan:
    """Plan outer heat-capacity fraction patches when ``capacitance == 0`` and STEBBS is on."""
    plan = PatchPlan()
    physics = _read_physics_mapping(yaml_data)
    if physics is None:
        return plan
    rcmethod_value = _stebbs_switch(physics, "capacitance")

    if rcmethod_value == 0 and _stebbs_enabled_state(physics) is not False:
        for site_idx, site in _indexed_sites(yaml_data):
            props = _site_properties(site)
            if props is None:
                continue
            building_archetype = props.get("building_archetype", {})
            if model_mapping(building_archetype) is None:
                continue
            gid = site_gridid(site)

            for key in (
                "fraction_heat_capacity_roof_external",
                "fraction_heat_capacity_wall_external",
            ):
                frac_field = read_field(building_archetype, key)
                if frac_field.state == "malformed":
                    continue
                had_original = key in building_archetype
                old_frac = read_scalar(building_archetype, key)
                typed_frac = frac_field.or_none()
                if old_frac != 0.5:
                    plan.patches.append(
                        ConfigPatch(
                            path=f"sites[{site_idx}].properties.building_archetype.{key}",
                            action="set",
                            new_value=0.5,
                            old_value=old_frac,
                            had_original=had_original,
                        )
                    )
                    plan.record(
                        PlannedAdjustment(
                            parameter=f"building_archetype.{key}",
                            site_index=site_idx,
                            site_gridid=gid,
                            old_value=typed_frac,
                            new_value=0.5,
                            has_current_value=had_original,
                            reason=f"capacitance == 0, set {key} to 0.5",
                            physics=True,
                            rule_id="rcmethod_capacity_fix",
                            # capacitance 0 uses 0.5 whatever is given.
                            code=(
                                "field.omitted"
                                if old_frac is None
                                else "field.unused_value"
                            ),
                        )
                    )

    return plan


@_guard_science_plan
def plan_setpointmethod_patches(
    yaml_data: Mapping[str, Any], *, skip_when_stebbs_off: bool = True
) -> PatchPlan:
    """Plan setpoint scalar/profile cleanup patches based on ``stebbs.setpoint``."""
    plan = PatchPlan()
    physics = _read_physics_mapping(yaml_data)
    if physics is None:
        return plan
    if _stebbs_enabled_state(physics) is False and skip_when_stebbs_off:
        return plan

    setpointmethod = _stebbs_switch(physics, "setpoint")
    if setpointmethod is REJECTED:
        return plan
    for site_idx, site in _indexed_sites(yaml_data):
        building_archetype = read_section(
            site, "properties", "building_archetype"
        ).or_default()
        if building_archetype is None:
            continue
        gid = site_gridid(site)

        if setpointmethod == 2:
            for param in (
                "setpoint_temperature_heating_air",
                "setpoint_temperature_cooling_air",
            ):
                if param in building_archetype:
                    old_val = read_field(
                        building_archetype, param, Kind.FLOAT
                    ).or_none()
                    if old_val is not None:
                        plan.patches.append(
                            ConfigPatch(
                                path=f"sites[{site_idx}].properties.building_archetype.{param}",
                                action="set",
                                new_value=None,
                                old_value=old_val,
                            )
                        )
                        plan.record(
                            PlannedAdjustment(
                                parameter=f"building_archetype.{param}",
                                site_index=site_idx,
                                site_gridid=gid,
                                old_value=old_val,
                                new_value=None,
                                unit="C",
                                has_current_value=True,
                                reason="setpoint == 2, parameter not needed",
                                physics=False,
                                destructive=True,
                                rule_id="setpoint_cleanup",
                                code="field.unused_value",
                            )
                        )
        elif setpointmethod in (0, 1):
            for prof_param in (
                "profile_setpoint_temperature_heating_air",
                "profile_setpoint_temperature_cooling_air",
            ):
                profile = building_archetype.get(prof_param)
                if model_mapping(profile) is None:
                    continue
                for daytype in ("working_day", "holiday"):
                    day_profile = profile.get(daytype)
                    if model_mapping(day_profile) is None or not validate_ref_tree(
                        day_profile
                    ):
                        continue
                    orig_values = collect_nullifiable_values(day_profile)
                    if orig_values:
                        plan.patches.append(
                            ConfigPatch(
                                path=(
                                    f"sites[{site_idx}].properties.building_archetype."
                                    f"{prof_param}.{daytype}"
                                ),
                                action="nullify_tree",
                                old_value=orig_values,
                                had_original=True,
                                source=bridge_columns("ModelPhysics")["setpoint"],
                            )
                        )
                        preview = _summarise_path_list(list(orig_values))
                        plan.record(
                            PlannedAdjustment(
                                parameter=f"building_archetype.{prof_param}.{daytype}",
                                site_index=site_idx,
                                site_gridid=gid,
                                old_value=None,
                                new_value=None,
                                unit="C",
                                has_current_value=False,
                                reason=(
                                    f"setpoint == {setpointmethod}; set {preview} "
                                    "to null (profile entries not needed)"
                                ),
                                suggest_reason=(
                                    f"setpoint == {setpointmethod}; would set {preview} "
                                    "to null (profile entries not needed)"
                                ),
                                physics=False,
                                destructive=True,
                                rule_id="setpoint_cleanup",
                                code="field.unused_value",
                            )
                        )

    return plan


SOILSTORE_MIN_MM = SOILSTORE_DRY_START_MM


@_guard_science_plan
def plan_soilstore_initialisation_patches(yaml_data: Mapping[str, Any]) -> PatchPlan:
    """Plan physics-changing SoilstoreState initialisation patches (consent-gated).

    Any supplied initial ``soilstore`` from zero to ``soil_store_capacity``
    (or legacy ``soilstorecap``) is kept, including one below 10 mm, which
    Phase B reports as a dry start (gh#2697):
    - If ``capacity < 10.0`` (zero included), no patch is emitted (Phase B
      reports ``needs_input`` for a null or over-capacity value).
    - For active non-water surfaces (``sfr > 0``) with ``capacity >= 10.0``:
      - If ``initial_states.<surface>.soilstore`` (or legacy ``soilstore_id``)
        is explicitly ``None``, proposes ``max(10.0, 0.5 * capacity)``.
      - If ``soilstore > capacity``, proposes clamping to ``capacity``.
    """
    DEFAULT_SOILSTORE_MM = 150.0
    plan = PatchPlan()
    for site_idx, site in _indexed_sites(yaml_data):
        props = _site_properties(site)
        if props is None:
            continue
        land_cover = props.get("land_cover")
        if model_mapping(land_cover) is None:
            continue
        has_initial_states = "initial_states" in site
        initial_states = site.get("initial_states")
        if has_initial_states and model_mapping(initial_states) is None:
            continue
        gid = site_gridid(site)

        for surface_type in SURFACE_TYPES:
            if surface_type == "water":
                continue
            surf_props = land_cover.get(surface_type)
            if model_mapping(surf_props) is None:
                continue
            sfr = surface_fraction(surf_props)
            if sfr is None or sfr <= 0:
                continue
            if isinstance(initial_states, Mapping) and surface_type in initial_states:
                surf_state = initial_states.get(surface_type)
                if model_mapping(surf_state) is None:
                    continue
            else:
                surf_state = None
            if isinstance(surf_state, Mapping) and "soilstore" in surf_state:
                state_key = "soilstore"
                had_original = True
            elif isinstance(surf_state, Mapping) and "soilstore_id" in surf_state:
                state_key = "soilstore_id"
                had_original = True
            else:
                state_key = "soilstore"
                had_original = False
            current = read_field(
                surf_state, state_key, Kind.FLOAT, default=DEFAULT_SOILSTORE_MM
            )
            if current.state in {"malformed", "placeholder"}:
                continue
            cur_raw = current.or_none()
            cap = read_field(
                surf_props,
                "soil_store_capacity",
                default=surf_props.get(
                    bridge_columns("SurfaceProperties")["soil_store_capacity"]
                ),
            ).or_none()
            if cap is None or cap < SOILSTORE_MIN_MM:
                continue
            init_val = round(max(SOILSTORE_MIN_MM, 0.5 * cap), 6)
            if not had_original:
                if DEFAULT_SOILSTORE_MM > cap:
                    target_val = cap
                    problem = "value.out_of_range"
                    reason = (
                        f"Clamp omitted {state_key} (effective default "
                        f"{DEFAULT_SOILSTORE_MM:g} mm) on {surface_type} to "
                        f"soil_store_capacity ({cap:g} mm)"
                    )
                else:
                    continue
            elif cur_raw is None:
                target_val = init_val
                problem = "field.omitted"
                reason = (
                    f"Initialise null {state_key} on {surface_type} to "
                    f"{target_val:g} mm (within [{SOILSTORE_MIN_MM:g}, {cap:g}] mm)"
                )
            else:
                cur_f = as_float(cur_raw)
                if cur_f is None:
                    continue
                if cur_f > cap:
                    target_val = cap
                    problem = "value.out_of_range"
                    reason = (
                        f"Clamp {state_key} ({cur_f:g}) on {surface_type} to "
                        f"soil_store_capacity ({cap:g} mm)"
                    )
                else:
                    continue

            plan.patches.append(
                ConfigPatch(
                    path=f"sites[{site_idx}].initial_states.{surface_type}.{state_key}",
                    action="set",
                    new_value=target_val,
                    old_value=cur_raw if had_original else None,
                    had_original=had_original,
                    source="soilstore_initialisation",
                )
            )
            plan.record(
                PlannedAdjustment(
                    parameter=f"initial_states.{surface_type}.{state_key}",
                    site_index=site_idx,
                    site_gridid=gid,
                    old_value=_coerce_numeric_metadata(cur_raw) if had_original else None,
                    new_value=target_val,
                    unit="mm",
                    has_current_value=had_original,
                    reason=reason,
                    physics=True,
                    destructive=False,
                    rule_id="soilstore_initialisation",
                    code=problem,
                )
            )
    return plan


def detect_wwr_same_surface_contradictions(
    yaml_data: Mapping[str, Any],
) -> list[tuple[int, Any, str]]:
    """Detect non-converging WWR=1 vs ``same_*_wall=1`` cycles before applying patches.

    When STEBBS is active, a site with
    ``ratio_window_to_wall == 1.0`` asks ``plan_stebbsmethod_wwr_patches`` to
    nullify external wall albedo/emissivity properties, while
    ``same_albedo_wall == 1`` or ``same_emissivity_wall == 1`` requires those
    exact archetype properties to be non-null and equal to wall layers.
    """
    physics = _read_physics_mapping(yaml_data)
    if physics is None:
        return []
    try:
        if _stebbs_enabled_state(physics) is not True:
            return []
        same_albedo_wall = _stebbs_switch(physics, "same_albedo_wall")
        same_emissivity_wall = _stebbs_switch(physics, "same_emissivity_wall")
    except (InvalidFieldValue, TypeError, ValueError):
        return []
    if same_albedo_wall != 1 and same_emissivity_wall != 1:
        return []

    contradictions: list[tuple[int, Any, str]] = []
    for site_idx, site in _indexed_sites(yaml_data):
        props = _site_properties(site)
        if props is None:
            continue
        bldgarc = props.get("building_archetype")
        if model_mapping(bldgarc) is None:
            continue
        wwr = read_field(bldgarc, "ratio_window_to_wall").or_none()
        if wwr != 1.0:
            continue
        gid = site_gridid(site)
        switches: list[str] = []
        if same_albedo_wall == 1:
            switches.append("same_albedo_wall=1 (requires reflectivity_wall_external)")
        if same_emissivity_wall == 1:
            switches.append(
                "same_emissivity_wall=1 (requires emissivity_wall_external)"
            )
        contradictions.append((
            site_idx,
            gid,
            (
                "Contradictory fix cycle: ratio_window_to_wall == 1.0 nullifies "
                "external wall archetype parameters while "
                f"{' and '.join(switches)} requires them to be non-null. "
                "Disable same_*_wall or set ratio_window_to_wall < 1.0."
            ),
        ))
    return contradictions


def held_wall_fields(physics):
    """Return protected archetype fields, or None when WWR cleanup must stop."""
    capacitance = _stebbs_switch(physics, "capacitance")
    if capacitance is REJECTED:
        return None
    held = (
        set(STEBBS_PARAMETERISED_WALL_BULK_REQUIRED)
        if capacitance == RCMethod.PARAMETERISE.value
        else set()
    )
    for switch, name in (
        ("same_albedo_wall", "reflectivity_wall_external"),
        ("same_emissivity_wall", "emissivity_wall_external"),
    ):
        if _stebbs_switch(physics, switch) in {1, REJECTED}:
            held.add(name)
    return held


@_guard_science_plan
def plan_stebbsmethod_wwr_patches(yaml_data: Mapping[str, Any]) -> PatchPlan:
    """Plan WWR-dependent window/wall nullification patches when STEBBS is active.

    At a ratio of 1 the wall bulk-material fields in
    ``STEBBS_PARAMETERISED_WALL_BULK_REQUIRED`` are left alone when
    ``capacitance`` is ``parameterise``: the kernel still reads them there, and
    the typed check requires them (gh#2661).
    """
    plan = PatchPlan()
    physics = _read_physics_mapping(yaml_data)
    if physics is None or _stebbs_enabled_state(physics) is not True:
        return plan
    held = held_wall_fields(physics)
    if held is None:
        return plan
    wall_arch_params = tuple(
        param for param in WALL_PARAMS_ARCHETYPE if param not in held
    )

    for site_idx, site in _indexed_sites(yaml_data):
        stebbs = read_section(site, "properties", "stebbs").mapping
        bldgarc = read_section(site, "properties", "building_archetype").mapping
        gid = site_gridid(site)

        wwr = read_field(bldgarc, "ratio_window_to_wall").or_none()
        if wwr == 0.0:
            stebbs_params = WINDOW_PARAMS_STEBBS
            arch_params = WINDOW_PARAMS_ARCHETYPE
            reason = "WWR == 0; set window parameter to null"
            suggest_reason = "WWR == 0; would set window parameter to null"
        elif wwr == 1.0:
            stebbs_params = WALL_PARAMS_STEBBS
            arch_params = wall_arch_params
            reason = "WWR == 1; set external wall parameter to null"
            suggest_reason = "WWR == 1; would set external wall parameter to null"
        else:
            continue

        if stebbs is not None:
            for param in stebbs_params:
                if param in stebbs:
                    old_val = read_field(stebbs, param, Kind.FLOAT).or_none()
                    if old_val is not None:
                        plan.patches.append(
                            ConfigPatch(
                                path=f"sites[{site_idx}].properties.stebbs.{param}",
                                action="set",
                                new_value=None,
                                old_value=old_val,
                            )
                        )
                        plan.record(
                            PlannedAdjustment(
                                parameter=f"stebbs.{param}",
                                site_index=site_idx,
                                site_gridid=gid,
                                old_value=old_val,
                                new_value=None,
                                has_current_value=True,
                                reason=reason,
                                suggest_reason=suggest_reason,
                                physics=False,
                                destructive=True,
                                rule_id="wwr_wall_window_cleanup",
                                code="field.unused_value",
                            )
                        )

        if bldgarc is not None:
            for param in arch_params:
                if param in bldgarc:
                    old_val = read_field(bldgarc, param, Kind.FLOAT).or_none()
                    if old_val is not None:
                        plan.patches.append(
                            ConfigPatch(
                                path=f"sites[{site_idx}].properties.building_archetype.{param}",
                                action="set",
                                new_value=None,
                                old_value=old_val,
                            )
                        )
                        plan.record(
                            PlannedAdjustment(
                                parameter=f"building_archetype.{param}",
                                site_index=site_idx,
                                site_gridid=gid,
                                old_value=old_val,
                                new_value=None,
                                has_current_value=True,
                                reason=reason,
                                suggest_reason=suggest_reason,
                                physics=False,
                                destructive=True,
                                rule_id="wwr_wall_window_cleanup",
                                code="field.unused_value",
                            )
                        )

    return plan
