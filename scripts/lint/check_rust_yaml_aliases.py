#!/usr/bin/env python3
"""Guard: Rust YAML preprocessor registry must match the field-name ledger.

Also verifies that Rust parameter struct field identifiers use canonical
``snake_case`` names (no legacy fused spellings leaking into Rust internals)
and that ``PHYSICS_FAMILIES_RS`` matches Python ``PHYSICS_FAMILIES``.

Usage
-----
    python scripts/lint/check_rust_yaml_aliases.py

Check 1 -- preprocessor parity with the field-name ledger (gh#1322, gh#2690)
............................................................................

The Rust bridge (``src/suews_bridge/src/field_renames.rs``) keeps two tables,
``FIELD_RENAMES`` and ``FIELD_COMPAT_ALIASES``, that ``legacy_name_for``
chains together to fold YAML keys back to the 2026.4 legacy spellings the
hand-written parser in ``yaml_config.rs`` indexes by. Both tables are audited
directly against the single field-name ledger
(``src/supy/data_model/core/field_names.tsv``) without importing ``supy`` or
invoking ``cargo``:

* Every live post-2026.4 field rename/accept root across the Rust-bridged
  YAML owners must appear once in ``FIELD_RENAMES`` with its exact
  case-preserving 2026.4 root spelling.
* The effective lookup across ``FIELD_RENAMES`` followed by
  ``FIELD_COMPAT_ALIASES`` must match the full set of live post-2026.4 YAML
  spellings in ``field_names.tsv`` (current canonical names, master
  intermediates, public aliases, and accepted aliases, excluding retired
  fields and the 14 never-current ``2026.5.dev3`` intermediates), with no
  missing, extra, duplicate, or conflicting entries.
* Current canonical spellings whose downstream handler in ``yaml_config.rs``
  matches ``normalise_field_name`` by exact string equality (the profile
  handlers and ``power_density_lighting``) must map to their exact
  PascalCase 2026.4 root.

Check 2 -- Rust struct identifier parity (gh#1324)
..................................................

Rust parameter structs must not expose legacy fused identifiers
(``pub soildepth: f64``, ``pub laimax: f64``, etc.). Any ``pub <ident>``
matching a legacy 2026.4 root spelling (or its lowercased form where that
differs from the canonical name) fails with the canonical snake_case target.

Check 3 -- physics family registry parity (gh#972)
..................................................

``PHYSICS_FAMILIES_RS`` in ``src/suews_bridge/src/field_renames.rs`` must
stay in lockstep with ``PHYSICS_FAMILIES`` in
``src/supy/data_model/core/physics_families.py``.

Exit codes
----------
* 0 -- all checks pass.
* 1 -- drift detected in any check.
* 2 -- script or input failure (missing/malformed file or missing constant).
"""

from __future__ import annotations

import argparse
from collections import defaultdict
import csv
from dataclasses import dataclass
import io
import os
from pathlib import Path
import re
import sys

_REPO_ROOT = Path(__file__).resolve().parents[2]
_PY_LEDGER_FILE = Path("src/supy/data_model/core/field_names.tsv")
_RUST_REGISTRY_FILE = Path("src/suews_bridge/src/field_renames.rs")
_PY_FAMILIES_FILE = Path("src/supy/data_model/core/physics_families.py")

_REQUIRED_LEDGER_COLUMNS = frozenset({"owner", "at", "kind", "old", "new", "source"})

# Schema versions at or before the 2026.4.3 layout that the hand-written
# Rust parser in `yaml_config.rs` natively indexes by.
_PRE_RUST_BRIDGE_VERSIONS: frozenset[str] = frozenset({
    "2025.10",
    "2025.11",
    "2025.12",
    "2026.1",
    "2026.4",
})

# YAML model owners whose keys cross `FIELD_RENAMES` / `FIELD_COMPAT_ALIASES`.
# The four other owners with post-2026.4 ledger entries stay outside this set:
# - `ModelControl` and `OutputControl` are parsed directly by `yaml_config.rs`
#   in their current nested `forcing.file` / `output.dir` structure;
# - `SoilObservationConfig` is consumed only by Python pre-run forcing
#   conversion (`supy.util._forcing`), never by the Rust YAML parser;
# - `StebbsPhysics` is flattened ahead of the key-rename walk by
#   `flatten_stebbs_physics` (and `parameters`/`parameter_source` were retired
#   in schema `2026.6.dev28`).
_RUST_BRIDGE_OWNERS: frozenset[str] = frozenset({
    "ModelPhysics",
    "SurfaceProperties",
    "BuildingLayer",
    "LAIParams",
    "VegetatedSurfaceProperties",
    "EvetrProperties",
    "DectrProperties",
    "ArchetypeProperties",
    "StebbsProperties",
    "SnowParams",
    "CO2Params",
})

# Roots whose de-camelCased key is matched by exact string equality after
# `normalise_field_name` in `src/suews_bridge/src/yaml_config.rs`
# (profile handlers and `lighting_power_density`, excluding `ApplianceProfile`
# where `yaml_config.rs` explicitly matches `"applianceprofile"` too).
_EXACT_PASCAL_BRIDGE_ROOTS: frozenset[str] = frozenset({
    "MetabolismProfile",
    "HeatingSetpointTemperatureProfile",
    "CoolingSetpointTemperatureProfile",
    "HotWaterFlowProfile",
    "LightingPowerDensity",
})


class _ScriptError(RuntimeError):
    """Raised on missing/malformed inputs so `main()` exits with code 2."""


@dataclass(frozen=True)
class LedgerView:
    """Post-2026.4 rename view derived from ``field_names.tsv``."""

    roots: frozenset[str]
    curr_to_root: dict[str, str]
    root_to_curr: dict[str, str]
    all_to_root: dict[str, str]


@dataclass(frozen=True)
class RustRegistries:
    """Raw ordered pairs parsed from ``field_renames.rs``."""

    field_renames: list[tuple[str, str]]
    compat_aliases: list[tuple[str, str]]


@dataclass(frozen=True)
class _LoadedInputs:
    """All inputs loaded before running the three parity checks."""

    ledger: LedgerView
    rust: RustRegistries
    rust_struct_fields: dict[str, list[tuple[str, int]]]
    python_families: dict[str, dict[str, frozenset[int]]]
    rust_families: dict[str, dict[str, frozenset[int]]]


def _read_ledger_rows_by_owner(ledger_path: Path) -> dict[str, list[dict[str, str]]]:
    """Read post-2026.4 rows for Rust-bridged owners from ``field_names.tsv``."""
    try:
        raw_text = ledger_path.read_text(encoding="utf-8")
    except OSError as exc:
        raise _ScriptError(
            f"[rust-yaml-aliases-audit] missing Python field-name ledger: {ledger_path}"
        ) from exc

    non_comment_lines = [
        line
        for line in raw_text.splitlines()
        if line.strip() and not line.lstrip().startswith("#")
    ]
    if not non_comment_lines:
        raise _ScriptError(
            f"[rust-yaml-aliases-audit] field-name ledger is empty: {ledger_path}"
        )

    reader = csv.DictReader(io.StringIO("\n".join(non_comment_lines)), delimiter="\t")
    missing_cols = sorted(_REQUIRED_LEDGER_COLUMNS - set(reader.fieldnames or ()))
    if missing_cols:
        raise _ScriptError(
            f"[rust-yaml-aliases-audit] field-name ledger {ledger_path} is missing "
            f"required columns: {', '.join(missing_cols)}"
        )

    by_owner: dict[str, list[dict[str, str]]] = defaultdict(list)
    for row_idx, row in enumerate(reader, start=2):
        owner = (row.get("owner") or "").strip()
        at = (row.get("at") or "").strip()
        if owner not in _RUST_BRIDGE_OWNERS or at in _PRE_RUST_BRIDGE_VERSIONS:
            continue
        if None in row:
            raise _ScriptError(
                f"[rust-yaml-aliases-audit] malformed TSV row {row_idx} in "
                f"{ledger_path}: extra columns present"
            )
        by_owner[owner].append({k: (v or "").strip() for k, v in row.items()})
    return by_owner


def _replay_owner_rows(
    owner: str,
    rows: list[dict[str, str]],
    ledger_path: Path,
) -> tuple[dict[str, str], dict[str, set[str]], set[str]]:
    """Replay one owner's post-2026.4 events into ``(curr, spellings, retired)``."""
    orig: dict[str, str] = {}
    curr: dict[str, str] = {}
    retired: set[str] = set()
    spellings_for_root: dict[str, set[str]] = defaultdict(set)

    for row in rows:
        kind, old, new, source = row["kind"], row["old"], row["new"], row["source"]
        if kind in {"rename", "alias", "accept"} and (not old or not new):
            raise _ScriptError(
                f"[rust-yaml-aliases-audit] incomplete {kind} row for {owner} "
                f"in {ledger_path}: old={old!r}, new={new!r}"
            )
        if kind == "rename":
            root = orig.get(old, old)
            orig[old] = root
            orig[new] = root
            curr[root] = new
            # Exclude the 14 never-current 2026.5.dev3 intermediates declared
            # by #1337 (present only as DEV3_RENAMES left-hand sides).
            if "2026.5.dev3" not in source:
                spellings_for_root[root].add(new)
        elif kind == "alias":
            spellings_for_root[orig.get(new, new)].add(old)
        elif kind == "accept":
            orig[old] = old
            orig[new] = old
            curr[old] = new
            spellings_for_root[old].add(new)
        elif kind == "retire" and old:
            retired.add(orig.get(old, old))

    return curr, spellings_for_root, retired


def _record_consistent(
    mapping: dict[str, str],
    key: str,
    value: str,
    label: str,
    ledger_path: Path,
) -> None:
    prev = mapping.get(key)
    if prev is not None and prev != value:
        raise _ScriptError(
            f"[rust-yaml-aliases-audit] conflicting {label} in "
            f"{ledger_path}: {key!r} -> ({prev!r}, {value!r})"
        )
    mapping[key] = value


def _load_python_ledger(ledger_path: Path) -> LedgerView:
    """Replay post-2026.4 events in ``field_names.tsv`` for Rust-bridged owners.

    Reads the TSV directly with :mod:`csv` rather than importing ``supy`` so
    this lint runs in a bare CI checkout without a Rust+Fortran build.
    """
    by_owner = _read_ledger_rows_by_owner(ledger_path)

    roots: set[str] = set()
    curr_to_root: dict[str, str] = {}
    root_to_curr: dict[str, str] = {}
    all_to_root: dict[str, str] = {}

    for owner in sorted(by_owner):
        curr, spellings_for_root, retired = _replay_owner_rows(
            owner, by_owner[owner], ledger_path
        )
        for root, canonical in curr.items():
            if root in retired or canonical == root:
                continue
            _record_consistent(
                curr_to_root, canonical, root, "canonical target", ledger_path
            )
            _record_consistent(
                root_to_curr, root, canonical, "root target", ledger_path
            )
            roots.add(root)
        for root, spellings in spellings_for_root.items():
            if root in retired:
                continue
            for spelling in spellings:
                if spelling != root:
                    _record_consistent(
                        all_to_root, spelling, root, "spelling", ledger_path
                    )

    if not roots or not all_to_root:
        raise _ScriptError(
            f"[rust-yaml-aliases-audit] field-name ledger {ledger_path} produced "
            "no post-2026.4 Rust-bridged rename entries"
        )

    return LedgerView(
        roots=frozenset(roots),
        curr_to_root=curr_to_root,
        root_to_curr=root_to_curr,
        all_to_root=all_to_root,
    )


_RUST_FIELD_RENAMES_PATTERN = re.compile(
    r"pub\s+const\s+FIELD_RENAMES\s*:\s*&\[\(&str,\s*&str\)\]\s*=\s*&\[(?P<body>.*?)\];",
    re.DOTALL,
)
_RUST_COMPAT_ALIASES_PATTERN = re.compile(
    r"pub\s+const\s+FIELD_COMPAT_ALIASES\s*:\s*&\[\(&str,\s*&str\)\]\s*=\s*&\[(?P<body>.*?)\];",
    re.DOTALL,
)
_RUST_PAIR_PATTERN = re.compile(
    r'\(\s*"(?P<new>[^"]+)"\s*,\s*"(?P<old>[^"]+)"\s*,?\s*\)'
)
_RUST_LINE_COMMENT_PATTERN = re.compile(r"//[^\n]*")


def _parse_rust_pair_table(
    source: str, pattern: re.Pattern[str], const_name: str, rust_path: Path
) -> list[tuple[str, str]]:
    match = pattern.search(source)
    if match is None:
        raise _ScriptError(
            f"[rust-yaml-aliases-audit] could not locate {const_name} constant in "
            f"{rust_path}. Check that the declaration still starts with "
            f"`pub const {const_name}: &[(&str, &str)] = &[` and ends with `];`."
        )
    body = _RUST_LINE_COMMENT_PATTERN.sub("", match.group("body"))
    return list(_RUST_PAIR_PATTERN.findall(body))


def _load_rust_registries(rust_path: Path) -> RustRegistries:
    """Parse ``FIELD_RENAMES`` and ``FIELD_COMPAT_ALIASES`` from Rust source.

    The constant bodies are parsed with regex rather than compiled so this
    lint runs in Python-only CI environments without a Rust toolchain.
    """
    try:
        source = rust_path.read_text(encoding="utf-8")
    except OSError as exc:
        raise _ScriptError(
            f"[rust-yaml-aliases-audit] missing Rust registry file: {rust_path}"
        ) from exc

    return RustRegistries(
        field_renames=_parse_rust_pair_table(
            source, _RUST_FIELD_RENAMES_PATTERN, "FIELD_RENAMES", rust_path
        ),
        compat_aliases=_parse_rust_pair_table(
            source, _RUST_COMPAT_ALIASES_PATTERN, "FIELD_COMPAT_ALIASES", rust_path
        ),
    )


def _index_unique_pairs(
    pairs: list[tuple[str, str]], const_name: str
) -> tuple[dict[str, str], list[str]]:
    indexed: dict[str, str] = {}
    duplicates: list[str] = []
    for new, old in pairs:
        if new in indexed:
            duplicates.append(f"  ! {new!r}: duplicate key in {const_name}")
        else:
            indexed[new] = old
    return indexed, sorted(duplicates)


def _check_primary_table(ledger: LedgerView, fr_map: dict[str, str]) -> list[str]:
    """Check 1a: ``FIELD_RENAMES`` covers every 2026.4 root once with exact case."""
    lines: list[str] = []
    fr_roots_seen: dict[str, list[str]] = defaultdict(list)
    bad_entries: list[str] = []
    for new, old in sorted(fr_map.items()):
        fr_roots_seen[old].append(new)
        expected_root = ledger.all_to_root.get(new)
        if expected_root is None:
            bad_entries.append(
                f"  - {new!r} -> {old!r} (not a live post-2026.4 ledger spelling)"
            )
        elif old != expected_root:
            bad_entries.append(
                f"  ! {new!r}: FIELD_RENAMES -> {old!r}, "
                f"ledger requires exact root {expected_root!r}"
            )

    missing_roots = sorted(ledger.roots - set(fr_roots_seen))
    dup_roots = sorted(
        (root, sorted(keys)) for root, keys in fr_roots_seen.items() if len(keys) > 1
    )

    if missing_roots:
        lines.append("2026.4 roots present in ledger, missing from Rust FIELD_RENAMES:")
        for root in missing_roots:
            lines.append(f"  + {ledger.root_to_curr[root]!r} -> {root!r}")
    if dup_roots:
        lines.append("Duplicate 2026.4 roots in Rust FIELD_RENAMES:")
        for root, keys in dup_roots:
            lines.append(f"  ! {root!r} targeted by {', '.join(repr(k) for k in keys)}")
    if bad_entries:
        lines.append("Invalid or case-mismatched entries in Rust FIELD_RENAMES:")
        lines.extend(bad_entries)
    return lines


def _check_effective_lookup(
    ledger: LedgerView, rust_effective: dict[str, str]
) -> list[str]:
    """Check 1b: chained ``FIELD_RENAMES`` + ``FIELD_COMPAT_ALIASES`` coverage."""
    lines: list[str] = []
    missing_from_rust = sorted(set(ledger.all_to_root) - set(rust_effective))
    extra_in_rust = sorted(set(rust_effective) - set(ledger.all_to_root))

    mismatched: list[str] = []
    for name in sorted(set(ledger.all_to_root) & set(rust_effective)):
        expected_root = ledger.all_to_root[name]
        actual_old = rust_effective[name]
        needs_exact_pascal = (
            expected_root in _EXACT_PASCAL_BRIDGE_ROOTS
            and ledger.curr_to_root.get(name) == expected_root
        )
        if needs_exact_pascal and actual_old != expected_root:
            mismatched.append(
                f"  ! {name!r}: rust -> {actual_old!r}, "
                f"must preserve PascalCase root {expected_root!r} for yaml_config.rs"
            )
        elif actual_old not in {expected_root, expected_root.lower()}:
            mismatched.append(
                f"  ! {name!r}: ledger -> {expected_root!r}, rust -> {actual_old!r}"
            )

    if missing_from_rust:
        lines.append("Present in field_names.tsv ledger, missing in Rust:")
        for name in missing_from_rust:
            lines.append(f"  + {name!r} -> {ledger.all_to_root[name]!r}")
    if extra_in_rust:
        lines.append("Present in Rust, missing or retired in field_names.tsv ledger:")
        for name in extra_in_rust:
            lines.append(f"  - {name!r} -> {rust_effective[name]!r}")
    if mismatched:
        lines.append("Legacy-name target mismatch between ledger and Rust:")
        lines.extend(mismatched)
    return lines


def _check_registry_parity(
    ledger: LedgerView, rust: RustRegistries
) -> tuple[list[str], dict[str, str]]:
    """Compare ``field_names.tsv`` against Rust ``FIELD_RENAMES`` + ``FIELD_COMPAT_ALIASES``.

    Returns ``(diff_lines, rust_effective)`` where ``diff_lines`` is empty on
    an exact match and ``rust_effective`` is the chained lookup table used by
    ``legacy_name_for`` in ``field_renames.rs``.
    """
    fr_map, fr_dup_new = _index_unique_pairs(rust.field_renames, "FIELD_RENAMES")
    fca_map, fca_dup_new = _index_unique_pairs(
        rust.compat_aliases, "FIELD_COMPAT_ALIASES"
    )
    cross_conflicts = [
        f"  ! {new!r}: FIELD_RENAMES -> {fr_map[new]!r}, "
        f"FIELD_COMPAT_ALIASES -> {fca_map[new]!r}"
        for new in sorted(set(fr_map) & set(fca_map))
        if fr_map[new] != fca_map[new]
    ]

    lines: list[str] = []
    if fr_dup_new:
        lines.append("Duplicate keys inside Rust FIELD_RENAMES:")
        lines.extend(fr_dup_new)
    if fca_dup_new:
        lines.append("Duplicate keys inside Rust FIELD_COMPAT_ALIASES:")
        lines.extend(fca_dup_new)
    if cross_conflicts:
        lines.append(
            "Conflicting targets between FIELD_RENAMES and FIELD_COMPAT_ALIASES:"
        )
        lines.extend(cross_conflicts)

    rust_effective: dict[str, str] = {**fca_map, **fr_map}
    lines.extend(_check_primary_table(ledger, fr_map))
    lines.extend(_check_effective_lookup(ledger, rust_effective))
    return lines, rust_effective


_RUST_PARAM_MODULES = (
    "src/suews_bridge/src/soil.rs",
    "src/suews_bridge/src/lai.rs",
    "src/suews_bridge/src/snow_prm.rs",
    "src/suews_bridge/src/ohm_prm.rs",
    "src/suews_bridge/src/bioco2.rs",
    "src/suews_bridge/src/conductance.rs",
    "src/suews_bridge/src/lc_paved_prm.rs",
    "src/suews_bridge/src/lc_bldg_prm.rs",
    "src/suews_bridge/src/lc_evetr_prm.rs",
    "src/suews_bridge/src/lc_dectr_prm.rs",
    "src/suews_bridge/src/lc_grass_prm.rs",
    "src/suews_bridge/src/lc_bsoil_prm.rs",
    "src/suews_bridge/src/lc_water_prm.rs",
)

# Capture every `pub <ident>: <type>` struct-field declaration. The type may
# span several tokens (`[f64; NSURF]`, `[OhmCoefLc; 3]`, `BioCo2Prm`), so the
# pattern is permissive after the colon and only the identifier is harvested.
_RUST_PUB_FIELD_PATTERN = re.compile(
    r"^\s*pub\s+(?P<ident>[a-z_][A-Za-z0-9_]*)\s*:",
    re.MULTILINE,
)


def _collect_rust_struct_fields(
    module_paths: tuple[str, ...],
    rust_root: Path = Path("."),
) -> dict[str, list[tuple[str, int]]]:
    """Return ``{module_path: [(field_ident, line_no), ...]}``.

    Skips files that do not exist -- the check tolerates the module list
    drifting ahead of the repository layout during refactoring. Identifiers
    matching Rust keywords or types (``self``, ``Self``, ...) never survive
    the ``pub <ident>:`` shape so no extra filtering is needed.
    """
    collected: dict[str, list[tuple[str, int]]] = {}
    for rel_path in module_paths:
        path = rust_root / rel_path
        try:
            source = path.read_text(encoding="utf-8")
        except FileNotFoundError:
            continue
        fields: list[tuple[str, int]] = []
        for match in _RUST_PUB_FIELD_PATTERN.finditer(source):
            ident = match.group("ident")
            line_no = source.count("\n", 0, match.start()) + 1
            fields.append((ident, line_no))
        collected[rel_path] = fields
    return collected


def _find_rust_legacy_identifiers(
    root_to_curr: dict[str, str],
    rust_struct_fields: dict[str, list[tuple[str, int]]],
) -> list[tuple[str, int, str, str]]:
    """Flag Rust struct fields whose identifier is a legacy 2026.4 spelling.

    ``root_to_curr`` maps each live 2026.4 root spelling to its current
    canonical ``snake_case`` name. Both the exact root spelling and its
    lowercased form (whenever that differs from the lowercased canonical
    name, excluding single-word pairs like ``Occupants`` -> ``occupants``)
    are flagged.

    Returns a list of ``(path, line_no, legacy_ident, canonical_ident)``.
    """
    legacy_to_canonical: dict[str, str] = {}
    for root, canonical in root_to_curr.items():
        legacy_to_canonical[root] = canonical
        lowered = root.lower()
        if lowered != canonical.lower():
            legacy_to_canonical[lowered] = canonical

    findings: list[tuple[str, int, str, str]] = []
    for path, fields in rust_struct_fields.items():
        for ident, line_no in fields:
            canonical = legacy_to_canonical.get(ident)
            if canonical is not None:
                findings.append((path, line_no, ident, canonical))
    findings.sort()
    return findings


_PY_FAMILIES_FIELD_PATTERN = re.compile(
    r'"(?P<field>[a-z_]+)"\s*:\s*\{(?P<inner>[^{}]*?(?:\{[^{}]*\}[^{}]*?)*)\}',
    re.DOTALL,
)
_PY_FAMILIES_FAMILY_PATTERN = re.compile(
    r'"(?P<fam>[a-z_]+)"\s*:\s*frozenset\(\{(?P<codes>[0-9,\s]+)\}\)'
)
_RUST_FAMILIES_FIELD_PATTERN = re.compile(
    r'\(\s*"(?P<field>[a-z_]+)"\s*,\s*&\[\s*(?P<inner>(?:\([^)]*\)\s*,?\s*)+)\]\s*,?\s*\)',
    re.DOTALL,
)
_RUST_FAMILIES_FAMILY_PATTERN = re.compile(
    r'\(\s*"(?P<fam>[a-z_]+)"\s*,\s*&\[(?P<codes>[0-9,\s]*)\]\s*\)'
)


def _load_python_physics_families(
    families_path: Path,
) -> dict[str, dict[str, frozenset[int]]]:
    """Parse ``PHYSICS_FAMILIES`` from the Python module via regex.

    Avoids importing ``supy`` so this lint stays runnable in a bare CI
    checkout without a Rust+Fortran build.
    """
    try:
        source = families_path.read_text(encoding="utf-8")
    except OSError as exc:
        raise _ScriptError(
            f"[rust-yaml-aliases-audit] missing Python families file: {families_path}"
        ) from exc

    body_match = re.search(
        r"PHYSICS_FAMILIES\s*:\s*[^=]*=\s*\{(?P<body>.*?)^\}",
        source,
        re.DOTALL | re.MULTILINE,
    )
    if body_match is None:
        raise _ScriptError(
            "[rust-yaml-aliases-audit] could not locate PHYSICS_FAMILIES in "
            f"{families_path}."
        )

    body = body_match.group("body")
    result: dict[str, dict[str, frozenset[int]]] = {}
    for field_match in _PY_FAMILIES_FIELD_PATTERN.finditer(body):
        field = field_match.group("field")
        inner = field_match.group("inner")
        fams: dict[str, frozenset[int]] = {}
        for fm in _PY_FAMILIES_FAMILY_PATTERN.finditer(inner):
            codes = {int(c.strip()) for c in fm.group("codes").split(",") if c.strip()}
            fams[fm.group("fam")] = frozenset(codes)
        if fams:
            result[field] = fams
    return result


def _load_rust_physics_families(
    rust_path: Path,
) -> dict[str, dict[str, frozenset[int]]]:
    """Parse ``PHYSICS_FAMILIES_RS`` from the Rust source via regex."""
    try:
        source = rust_path.read_text(encoding="utf-8")
    except OSError as exc:
        raise _ScriptError(
            f"[rust-yaml-aliases-audit] missing Rust registry file: {rust_path}"
        ) from exc

    body_match = re.search(
        r"PHYSICS_FAMILIES_RS\s*:\s*&\[\(&str,\s*&\[\(&str,\s*FamilyCodes\)\]\)\]\s*=\s*&\[(?P<body>.*?)\];",
        source,
        re.DOTALL,
    )
    if body_match is None:
        raise _ScriptError(
            "[rust-yaml-aliases-audit] could not locate PHYSICS_FAMILIES_RS in "
            f"{rust_path}."
        )

    body = body_match.group("body")
    result: dict[str, dict[str, frozenset[int]]] = {}
    for field_match in _RUST_FAMILIES_FIELD_PATTERN.finditer(body):
        field = field_match.group("field")
        inner = field_match.group("inner")
        fams: dict[str, frozenset[int]] = {}
        for fm in _RUST_FAMILIES_FAMILY_PATTERN.finditer(inner):
            codes_str = fm.group("codes").strip()
            codes = (
                {int(c.strip()) for c in codes_str.split(",") if c.strip()}
                if codes_str
                else set()
            )
            fams[fm.group("fam")] = frozenset(codes)
        if fams:
            result[field] = fams
    return result


def _format_physics_families_diff(
    python_families: dict[str, dict[str, frozenset[int]]],
    rust_families: dict[str, dict[str, frozenset[int]]],
) -> str:
    """Return a human-readable diff of the two PHYSICS_FAMILIES registries.

    Both sides are keyed by the canonical snake_case field name.
    """
    lines: list[str] = []

    missing_in_rust = sorted(set(python_families) - set(rust_families))
    missing_in_python = sorted(set(rust_families) - set(python_families))
    in_both = set(python_families) & set(rust_families)

    if missing_in_rust:
        lines.append("PHYSICS_FAMILIES fields present in Python, missing in Rust:")
        for field in missing_in_rust:
            lines.append(f"  + {field!r}: {dict(python_families[field])}")
    if missing_in_python:
        lines.append("PHYSICS_FAMILIES fields present in Rust, missing in Python:")
        for field in missing_in_python:
            lines.append(f"  - {field!r}: {dict(rust_families[field])}")

    for field in sorted(in_both):
        py_fams = {k: set(v) for k, v in python_families[field].items()}
        rs_fams = {k: set(v) for k, v in rust_families[field].items()}
        if py_fams != rs_fams:
            lines.append(f"Family drift at {field!r}:")
            lines.append(f"  Python: {py_fams}")
            lines.append(f"  Rust:   {rs_fams}")

    return "\n".join(lines)


def _format_struct_diff(findings: list[tuple[str, int, str, str]]) -> str:
    """Return a human-readable block describing struct-identifier drift."""
    if not findings:
        return ""
    lines = ["Rust struct fields still using legacy fused identifiers:"]
    for path, line_no, legacy, canonical in findings:
        lines.append(f"  - {path}:{line_no}: {legacy!r} -> should be {canonical!r}")
    return "\n".join(lines)


def _build_parser() -> argparse.ArgumentParser:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument(
        "--ledger",
        type=Path,
        default=_REPO_ROOT / _PY_LEDGER_FILE,
        help="Path to the Python field-name ledger TSV.",
    )
    parser.add_argument(
        "--rust-registry",
        type=Path,
        default=_REPO_ROOT / _RUST_REGISTRY_FILE,
        help="Path to Rust field_renames.rs.",
    )
    parser.add_argument(
        "--python-families",
        type=Path,
        default=_REPO_ROOT / _PY_FAMILIES_FILE,
        help="Path to Python physics_families.py.",
    )
    parser.add_argument(
        "--rust-root",
        type=Path,
        default=_REPO_ROOT,
        help="Repository root used to locate Rust parameter struct modules.",
    )
    return parser


def _load_inputs(args: argparse.Namespace) -> _LoadedInputs:
    return _LoadedInputs(
        ledger=_load_python_ledger(args.ledger),
        rust=_load_rust_registries(args.rust_registry),
        rust_struct_fields=_collect_rust_struct_fields(
            _RUST_PARAM_MODULES, rust_root=args.rust_root
        ),
        python_families=_load_python_physics_families(args.python_families),
        rust_families=_load_rust_physics_families(args.rust_registry),
    )


def _families_as_sets(
    families: dict[str, dict[str, frozenset[int]]],
) -> dict[str, dict[str, set[int]]]:
    return {
        field: {k: set(v) for k, v in fams.items()} for field, fams in families.items()
    }


def main(argv: list[str] | None = None) -> int:
    """CLI entry point -- returns a process exit code (0/1/2)."""
    args = _build_parser().parse_args(argv)

    try:
        loaded = _load_inputs(args)
    except _ScriptError as exc:
        print(str(exc), file=sys.stderr)
        return 2

    registry_diff_lines, rust_effective = _check_registry_parity(
        loaded.ledger, loaded.rust
    )
    struct_findings = _find_rust_legacy_identifiers(
        loaded.ledger.root_to_curr, loaded.rust_struct_fields
    )
    # Families: both sides keyed by snake_case field names (Rust collapse
    # runs before the legacy-name rewrite, so family tags like `stebbs`
    # do not collide with ModelPhysics field names -- gh#972).
    families_match = _families_as_sets(loaded.python_families) == _families_as_sets(
        loaded.rust_families
    )

    if not registry_diff_lines and not struct_findings and families_match:
        print(
            "[rust-yaml-aliases-audit] OK: "
            f"{len(loaded.ledger.roots)} roots / {len(rust_effective)} effective "
            "(new, old) alias pairs match; "
            f"{sum(len(f) for f in loaded.rust_struct_fields.values())} "
            "Rust struct fields all use canonical identifiers; "
            f"{len(loaded.python_families)} physics-family entries match."
        )
        return 0

    if registry_diff_lines:
        diff = "\n".join(registry_diff_lines)
        print(
            "[rust-yaml-aliases-audit] FAILED -- Python field_names.tsv ledger "
            "and Rust FIELD_RENAMES / FIELD_COMPAT_ALIASES are out of sync.\n"
            "\n"
            f"{diff}\n"
            "\n"
            "Update the field-name ledger or Rust preprocessor tables to match. "
            f"The Python ledger lives at {_PY_LEDGER_FILE}; the Rust registry "
            f"lives at {_RUST_REGISTRY_FILE}.",
            file=sys.stderr,
        )

    if struct_findings:
        struct_diff = _format_struct_diff(struct_findings)
        print(
            "[rust-yaml-aliases-audit] FAILED -- Rust parameter structs "
            "still expose legacy fused field identifiers.\n"
            "\n"
            f"{struct_diff}\n"
            "\n"
            "Rename the struct fields to the canonical snake_case names "
            "listed above. Assignment sites in yaml_config.rs should write "
            "to the new identifier; YAML path strings stay on the legacy "
            "spelling (the field_renames.rs preprocessor normalises them).",
            file=sys.stderr,
        )

    if not families_match:
        families_diff = _format_physics_families_diff(
            loaded.python_families, loaded.rust_families
        )
        print(
            "[rust-yaml-aliases-audit] FAILED -- Python PHYSICS_FAMILIES and "
            "Rust PHYSICS_FAMILIES_RS are out of sync (gh#972).\n"
            "\n"
            f"{families_diff}\n"
            "\n"
            f"Python registry: {_PY_FAMILIES_FILE}; "
            f"Rust registry: {_RUST_REGISTRY_FILE}. "
            "Both sides key by the canonical snake_case field name.",
            file=sys.stderr,
        )

    return 1


if __name__ == "__main__":
    # Pin CWD to the repo root so relative invocations behave consistently
    # even when invoked from a subdirectory.
    os.chdir(_REPO_ROOT)
    sys.exit(main())
