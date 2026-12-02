"""Dual-layout test path and pytest node-ID helpers for Wave 3 (#2368).

Provides a single source of truth for resolving test file paths and pytest
node IDs across both the legacy ``test/`` layout (``core``, ``data_model``,
``io_tests``, ``cmd``, ``docs``, ``knowledge``, ``mcp``, ``umep``, ``physics``,
and root-level ``test/test_*.py``) and the Wave 3 axis-bijection layout
(``tooling``, ``unit``, ``native``, ``physics``, ``e2e``).

Exact matches always take precedence. Cross-layout fallbacks require a strict
1-to-1 unambiguous match between one legacy path and one Wave 3 path in a
different top-level ``test/`` subdirectory with the same file basename (and
member suffix for pytest node IDs).
"""

from __future__ import annotations

from collections import defaultdict
from collections.abc import Iterable, Sequence
from pathlib import Path

LEGACY_TEST_SUBDIRS: frozenset[str] = frozenset({
    "core",
    "data_model",
    "io_tests",
    "cmd",
    "docs",
    "knowledge",
    "mcp",
    "umep",
    "physics",
})

WAVE3_TEST_SUBDIRS: frozenset[str] = frozenset({
    "tooling",
    "unit",
    "native",
    "physics",
    "e2e",
})

LEGACY_LAYOUT_DIRS: tuple[str, ...] = (
    "test/core",
    "test/data_model",
    "test/io_tests",
    "test/cmd",
    "test/docs",
    "test/knowledge",
    "test/mcp",
    "test/umep",
    "test/physics",
)

WAVE3_LAYOUT_DIRS: tuple[str, ...] = (
    "test/tooling",
    "test/unit",
    "test/native",
    "test/physics",
    "test/e2e",
)


def normalise_posix_path(path: str) -> str:
    """Return a repository-relative POSIX path without leading ``./`` prefixes.

    Parameters
    ----------
    path : str
        Raw relative path string (POSIX or Windows separators).

    Returns
    -------
    str
        Normalised POSIX path string.
    """
    normalised = path.replace("\\", "/")
    while normalised.startswith("./"):
        normalised = normalised[2:]
    return normalised


def split_node_id(node_id: str) -> tuple[str, str | None]:
    """Split a pytest node ID into ``(normalised_file_path, member_suffix)``.

    Parameters
    ----------
    node_id : str
        Pytest node ID (``file::member``) or bare file path.

    Returns
    -------
    tuple[str, str | None]
        Normalised file path and optional member suffix after the first ``::``.
    """
    if "::" not in node_id:
        return normalise_posix_path(node_id), None
    file_part, member_part = node_id.split("::", 1)
    return normalise_posix_path(file_part), member_part


def _test_path_parts(rel_posix: str) -> tuple[str, ...] | None:
    """Return validated path segments for a relative path under ``test/``."""
    normalised = normalise_posix_path(rel_posix)
    if not normalised.startswith("test/"):
        return None
    parts = tuple(normalised.split("/"))
    if any(not part or part in {".", ".."} for part in parts):
        return None
    return parts


def _top_level_test_subdir(parts: tuple[str, ...]) -> str:
    """Return the first subdirectory under ``test/``, or ``""`` for root files."""
    return parts[1] if len(parts) >= 3 else ""


def is_legacy_test_path(rel_posix: str) -> bool:
    """Return True when ``rel_posix`` lies in the legacy ``test/`` layout.

    Parameters
    ----------
    rel_posix : str
        Repository-relative path string.

    Returns
    -------
    bool
        ``True`` for root-level ``test/*.py`` files and paths under any
        subdirectory in ``LEGACY_TEST_SUBDIRS``.
    """
    parts = _test_path_parts(rel_posix)
    if parts is None:
        return False
    if len(parts) == 2:
        return parts[1].endswith(".py")
    return parts[1] in LEGACY_TEST_SUBDIRS


def is_wave3_test_path(rel_posix: str) -> bool:
    """Return True when ``rel_posix`` lies in the Wave 3 ``test/`` layout.

    Parameters
    ----------
    rel_posix : str
        Repository-relative path string.

    Returns
    -------
    bool
        ``True`` for paths under any subdirectory in ``WAVE3_TEST_SUBDIRS``.
    """
    parts = _test_path_parts(rel_posix)
    if parts is None or len(parts) < 3:
        return False
    return parts[1] in WAVE3_TEST_SUBDIRS


def is_cross_layout_pair(path_a: str, path_b: str) -> bool:
    """Return True when ``path_a`` and ``path_b`` form a legacy <-> Wave 3 file move.

    Requires distinct top-level ``test/`` subdirectories, identical file
    basenames, and one path in the legacy layout with the other in Wave 3.

    Parameters
    ----------
    path_a : str
        First repository-relative test file path.
    path_b : str
        Second repository-relative test file path.

    Returns
    -------
    bool
        ``True`` when the two paths represent a valid legacy <-> Wave 3 move.
    """
    parts_a = _test_path_parts(path_a)
    parts_b = _test_path_parts(path_b)
    if parts_a is None or parts_b is None:
        return False
    if parts_a == parts_b:
        return False
    if parts_a[-1] != parts_b[-1]:
        return False
    if _top_level_test_subdir(parts_a) == _top_level_test_subdir(parts_b):
        return False
    norm_a = "/".join(parts_a)
    norm_b = "/".join(parts_b)
    return (is_legacy_test_path(norm_a) and is_wave3_test_path(norm_b)) or (
        is_wave3_test_path(norm_a) and is_legacy_test_path(norm_b)
    )


def _pair_cross_layout_remaining(
    unmatched_sources: Sequence[str],
    remaining_targets: Sequence[str],
) -> dict[str, str]:
    """Pair remaining unmatched nodes strictly 1-to-1 across legacy and Wave 3 layouts."""
    targets_by_key: dict[tuple[str, str | None], list[tuple[str, str]]] = defaultdict(
        list
    )
    for tgt in remaining_targets:
        tgt_file, tgt_member = split_node_id(tgt)
        tgt_parts = _test_path_parts(tgt_file)
        if tgt_parts is None:
            continue
        targets_by_key[tgt_parts[-1], tgt_member].append((tgt, tgt_file))

    src_candidates: dict[str, list[str]] = {}
    tgt_candidates: dict[str, list[str]] = defaultdict(list)
    for src in unmatched_sources:
        src_file, src_member = split_node_id(src)
        src_parts = _test_path_parts(src_file)
        if src_parts is None:
            continue
        matches = [
            tgt
            for tgt, tgt_file in targets_by_key.get((src_parts[-1], src_member), ())
            if is_cross_layout_pair(src_file, tgt_file)
        ]
        if matches:
            src_candidates[src] = matches
            for tgt in matches:
                tgt_candidates[tgt].append(src)

    return {
        src: matches[0]
        for src, matches in src_candidates.items()
        if len(matches) == 1 and len(tgt_candidates[matches[0]]) == 1
    }


def build_cross_layout_node_map(
    source_nodes: Iterable[str],
    target_nodes: Iterable[str],
) -> dict[str, str]:
    """Map ``source_nodes`` onto ``target_nodes`` with exact-first cross-layout fallback.

    Step 1 consumes all exact string matches (normalised POSIX paths).
    Step 2 pairs remaining unmatched source and target entries only when they
    share the same ``(basename, member_suffix)``, satisfy
    :func:`is_cross_layout_pair`, and form a strict 1-to-1 unambiguous match.

    Parameters
    ----------
    source_nodes : Iterable[str]
        Node IDs or file paths to look up.
    target_nodes : Iterable[str]
        Available target node IDs or file paths (for example a baseline or
        inventory key set).

    Returns
    -------
    dict[str, str]
        Mapping from original ``source_node`` string to original
        ``target_node`` string for every exact or unambiguous cross-layout match.
    """
    sources = list(dict.fromkeys(source_nodes))
    targets = list(dict.fromkeys(target_nodes))
    target_set = set(targets)

    norm_targets: dict[str, list[str]] = defaultdict(list)
    for tgt in targets:
        tgt_file, tgt_member = split_node_id(tgt)
        norm_key = tgt_file if tgt_member is None else f"{tgt_file}::{tgt_member}"
        norm_targets[norm_key].append(tgt)

    mapping: dict[str, str] = {}
    used_targets: set[str] = set()
    unmatched_sources: list[str] = []

    for src in sources:
        if src in target_set:
            mapping[src] = src
            used_targets.add(src)
            continue
        src_file, src_member = split_node_id(src)
        norm_key = src_file if src_member is None else f"{src_file}::{src_member}"
        exact_norm = norm_targets.get(norm_key, [])
        if len(exact_norm) == 1 and exact_norm[0] not in used_targets:
            mapping[src] = exact_norm[0]
            used_targets.add(exact_norm[0])
            continue
        unmatched_sources.append(src)

    remaining_targets = [tgt for tgt in targets if tgt not in used_targets]
    if unmatched_sources and remaining_targets:
        mapping.update(
            _pair_cross_layout_remaining(unmatched_sources, remaining_targets)
        )
    return mapping


def resolve_existing_repo_path(
    repo_root: Path,
    candidates: Sequence[str],
    *,
    require_file: bool = True,
) -> str:
    """Resolve one existing repository-relative path from ordered dual-layout candidates.

    Parameters
    ----------
    repo_root : Path
        Repository root directory.
    candidates : Sequence[str]
        Ordered relative POSIX candidate paths (legacy and/or Wave 3).
    require_file : bool, optional
        When ``True`` (default), match regular files (``is_file()``); when
        ``False``, match any existing path (``exists()``).

    Returns
    -------
    str
        The unique existing candidate path, or ``candidates[0]`` when none
        exist (so callers emit their standard missing-path diagnostic).

    Raises
    ------
    ValueError
        If ``candidates`` is empty, contains an unsafe path, or more than one
        candidate exists simultaneously under ``repo_root``.
    """
    if not candidates:
        raise ValueError("candidates must be non-empty")

    unique_candidates: list[str] = []
    seen: set[str] = set()
    for raw in candidates:
        norm = normalise_posix_path(raw)
        path_obj = Path(norm)
        if not norm or path_obj.is_absolute() or ".." in path_obj.parts:
            raise ValueError(f"candidate path must be safe and repo-relative: {raw!r}")
        if norm not in seen:
            seen.add(norm)
            unique_candidates.append(norm)

    existing = [
        cand
        for cand in unique_candidates
        if (
            (repo_root / cand).is_file()
            if require_file
            else (repo_root / cand).exists()
        )
    ]
    if len(existing) > 1:
        raise ValueError(f"ambiguous dual-layout paths exist: {', '.join(existing)}")
    if len(existing) == 1:
        return existing[0]
    return unique_candidates[0]


def resolve_dual_layout_test_target(target: str, repo_root: Path) -> str:
    """Resolve a pytest target (``file`` or ``file::member``) across legacy and Wave 3 trees.

    When the literal file path exists under ``repo_root``, returns ``target``
    unchanged. Otherwise searches cross-layout directories (Wave 3 axis dirs
    for a legacy target, or legacy dirs for a Wave 3 target) for a unique
    matching basename.

    Parameters
    ----------
    target : str
        Pytest target string (file path or ``file::node`` selector).
    repo_root : Path
        Repository root directory.

    Returns
    -------
    str
        Resolved pytest target string (or original ``target`` when no file
        exists in either layout so pytest fails loudly on the original path).

    Raises
    ------
    RuntimeError
        If multiple cross-layout files match the target basename under
        ``repo_root``.
    """
    file_part, member_part = split_node_id(target)
    if (repo_root / file_part).is_file():
        return target

    parts = _test_path_parts(file_part)
    if parts is None:
        return target
    basename = parts[-1]

    search_dirs: list[str] = []
    if is_legacy_test_path(file_part):
        search_dirs.extend(WAVE3_LAYOUT_DIRS)
        if _top_level_test_subdir(parts) == "umep":
            search_dirs.append("test/native/umep")
    if is_wave3_test_path(file_part):
        search_dirs.extend(LEGACY_LAYOUT_DIRS)
        search_dirs.append("test")

    matches: list[str] = []
    seen: set[str] = set()
    for directory in search_dirs:
        candidate = f"{directory}/{basename}"
        if candidate in seen or not is_cross_layout_pair(file_part, candidate):
            continue
        seen.add(candidate)
        if (repo_root / candidate).is_file():
            matches.append(candidate)

    if len(matches) > 1:
        raise RuntimeError(
            f"Ambiguous dual-layout target {target!r}: matches {', '.join(sorted(matches))}"
        )
    if len(matches) == 1:
        resolved_file = matches[0]
        return (
            resolved_file if member_part is None else f"{resolved_file}::{member_part}"
        )
    return target
