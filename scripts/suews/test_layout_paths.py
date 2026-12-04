"""Dual-layout test path and pytest node-ID helpers for Wave 3 (#2368).

Provides a single source of truth for resolving test file paths and pytest
node IDs across both the legacy ``test/`` layout (``core``, ``data_model``,
``io_tests``, ``cmd``, ``docs``, ``knowledge``, ``mcp``, ``umep``, ``physics``,
and root-level ``test/test_*.py``) and the Wave 3 axis-bijection layout
(``tooling``, ``unit``, ``native``, ``physics``, ``e2e``).

Exact matches always take precedence. Cross-layout fallbacks require a strict
1-to-1 unambiguous match between one legacy path and one Wave 3 path in a
different top-level ``test/`` subdirectory with the same file basename (and
valid member suffix for pytest node IDs). Paths under the overlapping
``test/physics/`` directory only participate in cross-layout fallback when
opposite-layout provenance (``"legacy"`` vs ``"wave3"``) is established.
"""

from __future__ import annotations

from collections import defaultdict
from collections.abc import Iterable, Sequence
import os
from pathlib import Path
import stat

LEGACY_ONLY_SUBDIRS: frozenset[str] = frozenset({
    "core",
    "data_model",
    "io_tests",
    "cmd",
    "docs",
    "knowledge",
    "mcp",
    "umep",
})

WAVE3_ONLY_SUBDIRS: frozenset[str] = frozenset({
    "tooling",
    "unit",
    "native",
    "e2e",
})

SHARED_TEST_SUBDIRS: frozenset[str] = frozenset({"physics"})

LEGACY_TEST_SUBDIRS: frozenset[str] = LEGACY_ONLY_SUBDIRS | SHARED_TEST_SUBDIRS
WAVE3_TEST_SUBDIRS: frozenset[str] = WAVE3_ONLY_SUBDIRS | SHARED_TEST_SUBDIRS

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

_VALID_LAYOUTS: frozenset[str] = frozenset({"legacy", "wave3"})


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


def is_valid_node_member(member: str | None) -> bool:
    """Return True when ``member`` is ``None`` or a well-formed pytest member suffix.

    Preserves legitimate parametrised IDs (including ``::`` inside ``[...]``)
    while rejecting empty members (``file::``), empty path segments
    (``file::::test`` or ``file::test::``), missing test names (``file::[p]``),
    unclosed parameter brackets, leading/trailing whitespace, and control chars.

    Parameters
    ----------
    member : str | None
        Optional member suffix after the first ``::``.

    Returns
    -------
    bool
        ``True`` when ``member`` is ``None`` or structurally valid.
    """
    if member is None:
        return True
    if not member or member != member.strip():
        return False
    if any(ord(ch) < 0x20 or ord(ch) > 0x7E for ch in member):
        return False
    head, bracket, param_tail = member.partition("[")
    if not head:
        return False
    if bracket and (not param_tail or not param_tail.endswith("]")):
        return False
    segments = head.split("::")
    return all(seg and seg == seg.strip() for seg in segments)


def _validate_safe_repo_rel_path(raw: str, *, label: str = "path") -> str:
    """Validate and return a safe repo-relative POSIX path with no traversal."""
    if not isinstance(raw, str) or not raw or "\x00" in raw:
        raise ValueError(f"{label} must be safe and repo-relative: {raw!r}")
    if raw.startswith(("/", "\\")):
        raise ValueError(f"{label} must be safe and repo-relative: {raw!r}")
    normalised = normalise_posix_path(raw)
    if not normalised or normalised.startswith("/"):
        raise ValueError(f"{label} must be safe and repo-relative: {raw!r}")
    parts = normalised.split("/")
    if ":" in parts[0] or any(not part or part in {".", ".."} for part in parts):
        raise ValueError(f"{label} must be safe and repo-relative: {raw!r}")
    return normalised


def _is_link_or_junction(path: Path) -> bool:
    """Return True if ``path`` is a symlink or a Windows directory junction."""
    return path.is_symlink() or path.is_junction()


def _check_existing_safe_repo_path(
    repo_root: Path,
    rel_posix: str,
    *,
    require_file: bool = True,
) -> bool:
    """Return True when ``repo_root / rel_posix`` exists safely without symlinks.

    Raises
    ------
    ValueError
        If any path component beneath ``repo_root`` is a symlink or junction,
        or if the resolved target escapes ``repo_root``.
    """
    resolved_root = repo_root.resolve()
    parts = rel_posix.split("/")
    current = resolved_root
    for idx, part in enumerate(parts):
        current /= part
        try:
            st = os.lstat(current)
        except FileNotFoundError:
            return False
        except OSError as exc:
            raise ValueError(f"cannot inspect {rel_posix!r}: {exc}") from exc
        if stat.S_ISLNK(st.st_mode) or _is_link_or_junction(current):
            rel_bad = "/".join(parts[: idx + 1])
            raise ValueError(
                f"symlink or junction component not permitted: {rel_bad!r}"
            )
    resolved_target = current.resolve(strict=True)
    if not resolved_target.is_relative_to(resolved_root):
        raise ValueError(f"path escapes repository root: {rel_posix!r}")
    if require_file:
        return stat.S_ISREG(os.lstat(current).st_mode)
    return True


def _test_path_parts(rel_posix: str) -> tuple[str, ...] | None:
    """Return validated path segments for a relative path under ``test/``."""
    if not rel_posix or rel_posix.startswith(("/", "\\")):
        return None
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


def _path_layout_kind(parts: tuple[str, ...]) -> str:
    """Classify a validated ``test/`` path as legacy_only, wave3_only, shared, or other."""
    if len(parts) == 2:
        return "legacy_only" if parts[1].endswith(".py") else "other"
    subdir = parts[1]
    if subdir in LEGACY_ONLY_SUBDIRS:
        return "legacy_only"
    if subdir in WAVE3_ONLY_SUBDIRS:
        return "wave3_only"
    if subdir in SHARED_TEST_SUBDIRS:
        return "shared"
    return "other"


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
    return _path_layout_kind(parts) in {"legacy_only", "shared"}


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
    if parts is None:
        return False
    return _path_layout_kind(parts) in {"wave3_only", "shared"}


def infer_nodes_layout(nodes: Iterable[str]) -> str | None:
    """Infer ``"legacy"`` or ``"wave3"`` from disjoint layout-identifying paths.

    Returns ``None`` when ``nodes`` contains neither legacy-only nor Wave 3-only
    paths (for example only ``test/physics/``) or mixes both layouts.

    Parameters
    ----------
    nodes : Iterable[str]
        Pytest node IDs or repository-relative file paths.

    Returns
    -------
    str | None
        ``"legacy"``, ``"wave3"``, or ``None`` when indeterminate.
    """
    has_legacy = False
    has_wave3 = False
    for node in nodes:
        file_part, _ = split_node_id(node)
        parts = _test_path_parts(file_part)
        if parts is None:
            continue
        kind = _path_layout_kind(parts)
        if kind == "legacy_only":
            has_legacy = True
        elif kind == "wave3_only":
            has_wave3 = True
        if has_legacy and has_wave3:
            return None
    if has_legacy:
        return "legacy"
    if has_wave3:
        return "wave3"
    return None


def _subdir_has_test_files(subdir: Path) -> bool:
    """Return True if ``subdir`` is a non-link directory holding any ``test_*.py`` file."""
    if not subdir.is_dir() or _is_link_or_junction(subdir):
        return False
    for dirpath, dirnames, filenames in os.walk(subdir, followlinks=False):
        current_dir = Path(dirpath)
        dirnames[:] = [
            d
            for d in dirnames
            if d != "__pycache__" and not _is_link_or_junction(current_dir / d)
        ]
        for filename in filenames:
            if not (filename.startswith("test_") and filename.endswith(".py")):
                continue
            candidate = current_dir / filename
            if not _is_link_or_junction(candidate) and candidate.is_file():
                return True
    return False


def detect_repo_layout(repo_root: Path) -> str | None:
    """Detect whether ``repo_root / 'test'`` uses the legacy or Wave 3 layout.

    Non-test files (such as JSON baselines left under ``test/data_model/``)
    do not classify a tree as legacy once test modules live under Wave 3.

    Parameters
    ----------
    repo_root : Path
        Repository root directory.

    Returns
    -------
    str | None
        ``"legacy"``, ``"wave3"``, or ``None`` when mixed or absent.
    """
    test_root = repo_root / "test"
    if _is_link_or_junction(test_root) or not test_root.is_dir():
        return None
    has_legacy_tests = any(
        _subdir_has_test_files(test_root / d) for d in LEGACY_ONLY_SUBDIRS
    ) or any(
        child.is_file()
        and not _is_link_or_junction(child)
        and child.name.startswith("test_")
        and child.name.endswith(".py")
        for child in test_root.iterdir()
    )
    has_wave3_tests = any(
        _subdir_has_test_files(test_root / d) for d in WAVE3_ONLY_SUBDIRS
    )
    has_wave3_dir = any(
        (test_root / d).is_dir() and not _is_link_or_junction(test_root / d)
        for d in WAVE3_ONLY_SUBDIRS
    )
    if has_legacy_tests and not has_wave3_dir:
        return "legacy"
    if has_wave3_tests and not has_legacy_tests:
        return "wave3"
    if not has_legacy_tests and not has_wave3_tests:
        has_legacy_dir = any(
            (test_root / d).is_dir() and not _is_link_or_junction(test_root / d)
            for d in LEGACY_ONLY_SUBDIRS
        )
        if has_legacy_dir and not has_wave3_dir:
            return "legacy"
        if has_wave3_dir and not has_legacy_dir:
            return "wave3"
    return None


def _layouts_allow_cross_pair(
    kind_a: str,
    kind_b: str,
    source_layout: str | None,
    target_layout: str | None,
) -> bool:
    """Check whether layout kinds and provenance authorise a cross-layout pair."""
    if "other" in {kind_a, kind_b} or kind_a == kind_b:
        return False
    if source_layout is not None and source_layout == target_layout:
        return False
    if kind_a == "legacy_only" and kind_b == "wave3_only":
        return source_layout in {None, "legacy"} and target_layout in {None, "wave3"}
    if kind_a == "wave3_only" and kind_b == "legacy_only":
        return source_layout in {None, "wave3"} and target_layout in {None, "legacy"}
    if source_layout == "legacy" and target_layout == "wave3":
        return kind_a in {"legacy_only", "shared"} and kind_b in {
            "wave3_only",
            "shared",
        }
    return (
        source_layout == "wave3"
        and target_layout == "legacy"
        and kind_a in {"wave3_only", "shared"}
        and kind_b in {"legacy_only", "shared"}
    )


def is_cross_layout_pair(
    path_a: str,
    path_b: str,
    *,
    source_layout: str | None = None,
    target_layout: str | None = None,
) -> bool:
    """Return True when ``path_a`` and ``path_b`` form a legacy <-> Wave 3 file move.

    Requires distinct top-level ``test/`` subdirectories and identical file
    basenames. Strictly disjoint ``legacy_only`` <-> ``wave3_only`` pairs match
    unconditionally (unless contradicted by explicit same-layout provenance).
    Pairs involving the shared ``test/physics/`` directory require opposite
    ``source_layout`` and ``target_layout`` provenance (``"legacy"`` vs
    ``"wave3"``) and fail closed otherwise.

    Parameters
    ----------
    path_a : str
        Source repository-relative test file path.
    path_b : str
        Target repository-relative test file path.
    source_layout : str | None, optional
        Optional layout provenance of ``path_a`` (``"legacy"`` or ``"wave3"``).
    target_layout : str | None, optional
        Optional layout provenance of ``path_b`` (``"legacy"`` or ``"wave3"``).

    Returns
    -------
    bool
        ``True`` when the two paths represent a valid legacy <-> Wave 3 move.
    """
    if source_layout is not None and source_layout not in _VALID_LAYOUTS:
        raise ValueError(f"unknown source_layout {source_layout!r}")
    if target_layout is not None and target_layout not in _VALID_LAYOUTS:
        raise ValueError(f"unknown target_layout {target_layout!r}")

    parts_a = _test_path_parts(path_a)
    parts_b = _test_path_parts(path_b)
    if (
        parts_a is None
        or parts_b is None
        or parts_a == parts_b
        or parts_a[-1] != parts_b[-1]
        or _top_level_test_subdir(parts_a) == _top_level_test_subdir(parts_b)
    ):
        return False

    return _layouts_allow_cross_pair(
        _path_layout_kind(parts_a),
        _path_layout_kind(parts_b),
        source_layout,
        target_layout,
    )


def _pair_cross_layout_remaining(
    unmatched_sources: Sequence[str],
    remaining_targets: Sequence[str],
    *,
    source_layout: str | None,
    target_layout: str | None,
) -> dict[str, str]:
    """Pair remaining unmatched nodes strictly 1-to-1 across legacy and Wave 3 layouts."""
    targets_by_key: dict[tuple[str, str | None], list[tuple[str, str]]] = defaultdict(
        list
    )
    for tgt in remaining_targets:
        tgt_file, tgt_member = split_node_id(tgt)
        if not is_valid_node_member(tgt_member):
            continue
        tgt_parts = _test_path_parts(tgt_file)
        if tgt_parts is None:
            continue
        targets_by_key[tgt_parts[-1], tgt_member].append((tgt, tgt_file))

    src_candidates: dict[str, list[str]] = {}
    tgt_candidates: dict[str, list[str]] = defaultdict(list)
    for src in unmatched_sources:
        src_file, src_member = split_node_id(src)
        if not is_valid_node_member(src_member):
            continue
        src_parts = _test_path_parts(src_file)
        if src_parts is None:
            continue
        matches = [
            tgt
            for tgt, tgt_file in targets_by_key.get((src_parts[-1], src_member), ())
            if is_cross_layout_pair(
                src_file,
                tgt_file,
                source_layout=source_layout,
                target_layout=target_layout,
            )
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


def _norm_node_key(node_id: str) -> str:
    """Return canonical normalised node key ``<posix_file>[::<member>]``."""
    file_part, member_part = split_node_id(node_id)
    return file_part if member_part is None else f"{file_part}::{member_part}"


def _resolve_exact_node_matches(
    sources: Sequence[str],
    targets: Sequence[str],
) -> tuple[dict[str, str], set[str], list[str]]:
    """Resolve literal exact matches first, then unique normalised aliases.

    Both passes are strictly 1-to-1 and order-independent. Sources whose
    normalised key already exists in ``targets`` are never passed forward to
    cross-layout fallback.
    """
    target_set = set(targets)
    all_target_norm_keys = {_norm_node_key(tgt) for tgt in targets}
    mapping: dict[str, str] = {}
    used_targets: set[str] = set()

    after_literal: list[str] = []
    for src in sources:
        if src in target_set:
            mapping[src] = src
            used_targets.add(src)
        else:
            after_literal.append(src)

    norm_targets: dict[str, list[str]] = defaultdict(list)
    for tgt in targets:
        if tgt not in used_targets:
            norm_targets[_norm_node_key(tgt)].append(tgt)

    norm_sources: dict[str, list[str]] = defaultdict(list)
    for src in after_literal:
        norm_sources[_norm_node_key(src)].append(src)

    unmatched_sources: list[str] = []
    for src in after_literal:
        norm_key = _norm_node_key(src)
        exact_norm = norm_targets.get(norm_key, [])
        if (
            len(norm_sources[norm_key]) == 1
            and len(exact_norm) == 1
            and exact_norm[0] not in used_targets
        ):
            mapping[src] = exact_norm[0]
            used_targets.add(exact_norm[0])
        elif norm_key not in all_target_norm_keys:
            unmatched_sources.append(src)

    return mapping, used_targets, unmatched_sources


def build_cross_layout_node_map(
    source_nodes: Iterable[str],
    target_nodes: Iterable[str],
    *,
    source_layout: str | None = None,
    target_layout: str | None = None,
) -> dict[str, str]:
    """Map ``source_nodes`` onto ``target_nodes`` with exact-first cross-layout fallback.

    Pass 1 reserves all literal exact matches.
    Pass 2 pairs unique normalised aliases against remaining unused targets
    (strictly 1-to-1 and order-independent).
    Pass 3 pairs remaining unmatched source and target entries only when they
    carry valid member suffixes, share the same ``(basename, member_suffix)``,
    satisfy :func:`is_cross_layout_pair`, and form a strict 1-to-1 match.

    Parameters
    ----------
    source_nodes : Iterable[str]
        Node IDs or file paths to look up.
    target_nodes : Iterable[str]
        Available target node IDs or file paths (for example a baseline or
        inventory key set).
    source_layout : str | None, optional
        Optional layout provenance for ``source_nodes`` (inferred when ``None``).
    target_layout : str | None, optional
        Optional layout provenance for ``target_nodes`` (inferred when ``None``).

    Returns
    -------
    dict[str, str]
        Mapping from original ``source_node`` string to original
        ``target_node`` string for every exact or unambiguous cross-layout match.
    """
    sources = list(dict.fromkeys(source_nodes))
    targets = list(dict.fromkeys(target_nodes))
    mapping, used_targets, unmatched_sources = _resolve_exact_node_matches(
        sources, targets
    )

    used_target_norm_keys = {_norm_node_key(tgt) for tgt in used_targets}
    remaining_targets = [
        tgt
        for tgt in targets
        if tgt not in used_targets and _norm_node_key(tgt) not in used_target_norm_keys
    ]
    if unmatched_sources and remaining_targets:
        mapping.update(
            _pair_cross_layout_remaining(
                unmatched_sources,
                remaining_targets,
                source_layout=(
                    source_layout
                    if source_layout is not None
                    else infer_nodes_layout(sources)
                ),
                target_layout=(
                    target_layout
                    if target_layout is not None
                    else infer_nodes_layout(targets)
                ),
            )
        )
    return mapping


def resolve_existing_repo_path(
    repo_root: Path,
    candidates: Sequence[str],
    *,
    require_file: bool = True,
) -> str:
    """Resolve one existing repository-relative path from ordered dual-layout candidates.

    Rejects unsafe relative paths, symlinks/junctions under ``repo_root``, and
    ambiguous states where more than one candidate exists simultaneously.

    Parameters
    ----------
    repo_root : Path
        Repository root directory.
    candidates : Sequence[str]
        Ordered relative POSIX candidate paths (legacy and/or Wave 3).
    require_file : bool, optional
        When ``True`` (default), match regular files; when ``False``, match any
        existing non-symlink path.

    Returns
    -------
    str
        The unique existing candidate path, or ``candidates[0]`` when none
        exist (so callers emit their standard missing-path diagnostic).

    Raises
    ------
    ValueError
        If ``candidates`` is empty, contains an unsafe path, hits a symlink or
        junction component beneath ``repo_root``, or more than one candidate
        exists simultaneously.
    """
    if not candidates:
        raise ValueError("candidates must be non-empty")

    unique_candidates: list[str] = []
    seen: set[str] = set()
    for raw in candidates:
        norm = _validate_safe_repo_rel_path(raw, label="candidate path")
        if norm not in seen:
            seen.add(norm)
            unique_candidates.append(norm)

    existing = [
        cand
        for cand in unique_candidates
        if _check_existing_safe_repo_path(repo_root, cand, require_file=require_file)
    ]
    if len(existing) > 1:
        raise ValueError(f"ambiguous dual-layout paths exist: {', '.join(existing)}")
    if len(existing) == 1:
        return existing[0]
    return unique_candidates[0]


def _candidate_dirs_for_target(
    file_part: str,
    parts: tuple[str, ...],
    *,
    source_layout: str | None = None,
) -> tuple[str | None, list[str]]:
    """Return ``(effective_source_layout, search_dirs)`` for a target search."""
    target_kind = _path_layout_kind(parts)
    if target_kind == "legacy_only":
        effective_source_layout: str | None = "legacy"
    elif target_kind == "wave3_only":
        effective_source_layout = "wave3"
    else:
        effective_source_layout = source_layout

    search_dirs: list[str] = []
    if is_legacy_test_path(file_part):
        search_dirs.extend(WAVE3_LAYOUT_DIRS)
        if _top_level_test_subdir(parts) == "umep":
            search_dirs.append("test/native/umep")
    if is_wave3_test_path(file_part):
        search_dirs.extend(LEGACY_LAYOUT_DIRS)
        search_dirs.append("test")
    return effective_source_layout, search_dirs


def resolve_dual_layout_test_target(
    target: str,
    repo_root: Path,
    *,
    source_layout: str | None = None,
) -> str:
    """Resolve a pytest target (``file`` or ``file::member``) across legacy and Wave 3 trees.

    Validates target safety and rejects symlinks/junctions beneath ``repo_root``
    before matching either the literal target or cross-layout candidates.

    Parameters
    ----------
    target : str
        Pytest target string (file path or ``file::node`` selector).
    repo_root : Path
        Repository root directory.
    source_layout : str | None, optional
        Optional layout provenance (``"legacy"`` or ``"wave3"``) when resolving
        shared paths such as ``test/physics/`` whose path alone is layout-neutral.

    Returns
    -------
    str
        Resolved pytest target string (or original ``target`` when no file
        exists in either layout so pytest fails loudly on the original path).

    Raises
    ------
    ValueError
        If ``target`` uses an absolute path, traversal segment, invalid member
        suffix, or resolves through a symlink/junction beneath ``repo_root``.
    RuntimeError
        If multiple cross-layout files match the target basename under
        ``repo_root``.
    """
    raw_file, member_part = target.split("::", 1) if "::" in target else (target, None)
    file_part = _validate_safe_repo_rel_path(raw_file, label="target path")
    if not is_valid_node_member(member_part):
        raise ValueError(f"invalid pytest node member in target: {target!r}")

    if _check_existing_safe_repo_path(repo_root, file_part, require_file=True):
        return file_part if member_part is None else f"{file_part}::{member_part}"

    parts = _test_path_parts(file_part)
    if parts is None:
        return target
    repo_layout = detect_repo_layout(repo_root)
    eff_source_layout, search_dirs = _candidate_dirs_for_target(
        file_part, parts, source_layout=source_layout
    )

    matches: list[str] = []
    seen: set[str] = set()
    for directory in search_dirs:
        candidate = f"{directory}/{parts[-1]}"
        if candidate in seen or not is_cross_layout_pair(
            file_part,
            candidate,
            source_layout=eff_source_layout,
            target_layout=repo_layout,
        ):
            continue
        seen.add(candidate)
        if _check_existing_safe_repo_path(repo_root, candidate, require_file=True):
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
