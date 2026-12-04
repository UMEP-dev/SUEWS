#!/usr/bin/env python3
"""Static lint for pytest markers, lane coverage, and AST guards (gh#1300, gh#2349).

Complements ``test/conftest.py`` without importing ``supy`` so CI can lint
marker presence, lane coverage, and test-cost AST guards without a build.

Checks four invariants under ``test/``:
1. Every discoverable file outside ``AUTO_APPLIED_DIRS`` declares exactly one
   primary axis in ``AXIS_MARKERS`` via module ``pytestmark`` and uses no
   retired axis marker in ``RETIRED_AXIS_MARKERS``.
2. Every discoverable file lies inside ``Makefile``'s ``TEST_DEFAULT_PATHS`` or
   ``PERIPHERAL_TEST_DIRS`` (literal assignments only; dynamic Make fails closed).
3. ``parametrised_simulation``: parametrised tests do not run simulations directly.
4. ``unmarked_e2e`` / ``e2e_command_cap``: subprocess SUEWS CLI tests carry
   ``@pytest.mark.e2e`` and stay within per-command caps.

Syntactic AST Guards -- Documented Scope
----------------------------------------
Invariants 3 and 4 are fast, deterministic, syntactic-only AST lints for
ordinary test code, NOT an abstract interpreter or security sandbox against
obfuscated aliasing, dynamic ``getattr``, monkeypatching, or mutated globals:
- ``parametrised_simulation`` checks ``@pytest.mark.parametrize`` tests
  (function or ``Test*`` class) for direct or 1-hop module-helper calls to
  ``SUEWSSimulation.from_sample_data`` or ``<sim>.run(...)`` on simulation
  instances/``deepcopy`` or simulation-named variables (excluding ``subprocess``,
  ``asyncio``, ``CliRunner``/``runner``, and mock/namespace stubs).
- ``unmarked_e2e`` / ``e2e_command_cap`` checks ``subprocess.{run, Popen,
  check_output, check_call}`` (direct or 1-hop helpers) whose command resolves
  syntactically to ``SUEWS_CLI_COMMANDS`` or ``python -m supy|suews_mcp``;
  requires ``@pytest.mark.e2e`` and enforces ``DEFAULT_E2E_COMMAND_CAP`` per
  command (static sequence lengths in ``parametrize``; dynamic iterables = 1).
- Baseline ratchet (``test_ast_guards_baseline.json``) fails on new/increased
  debt AND stale entries; pass ``--update-ast-baseline`` to refresh.
Exits 0 when every check passes, 1 on lint or I/O failure, and 2 on CLI usage
error.
"""

from __future__ import annotations

import argparse
import ast
from collections import defaultdict
from collections.abc import Iterable, Mapping, Sequence
import itertools
import json
import math
import os
from pathlib import Path
import re
import shlex
import stat
import sys
from typing import NoReturn

AXIS_MARKERS: frozenset[str] = frozenset({"tooling", "unit", "native", "physics"})
RETIRED_AXIS_MARKERS: frozenset[str] = frozenset({"api"})
_LEGACY_ONLY_SUBDIRS: frozenset[str] = frozenset({
    "core",
    "data_model",
    "io_tests",
    "cmd",
    "docs",
    "knowledge",
    "mcp",
    "umep",
})
_WAVE3_ONLY_SUBDIRS: frozenset[str] = frozenset({
    "tooling",
    "unit",
    "native",
    "e2e",
})
_SHARED_TEST_SUBDIRS: frozenset[str] = frozenset({"physics"})
_VALID_LAYOUTS: frozenset[str] = frozenset({"legacy", "wave3"})
WAVE3_LAYOUT_DIRS: tuple[str, ...] = (
    "test/tooling",
    "test/unit",
    "test/native",
    "test/physics",
    "test/e2e",
)

# Directories whose tests pick up their primary axis (`native`) automatically
# via pytest_collection_modifyitems. Files under these prefixes do not declare
# a module-level axis (but are still checked for conflicts and lane coverage).
AUTO_APPLIED_DIRS: tuple[str, ...] = ("test/umep/", "test/native/umep/")

# Documented peripheral test surfaces intentionally excluded from Makefile's
# TEST_DEFAULT_PATHS (see Makefile and .claude/rules/00-project-essentials.md).
PERIPHERAL_TEST_DIRS: tuple[str, ...] = (
    "test/cmd",
    "test/mcp",
    "test/docs",
    "test/knowledge",
    "test/umep",
    "test/native/umep",
)

# Make parser regexes (applied to leading-whitespace-trimmed non-recipe lines).
_MAKE_WHITESPACE = " \t"
_COND_DIRECTIVE_RE = re.compile(r"^(?:ifeq|ifneq|ifdef|ifndef)(?:[ \t(]|$)")
_DEFINE_DIRECTIVE_RE = re.compile(
    r"^(?:(?:override|export|private)[ \t]+)*define[ \t]+[^ \t]+"
)
_INCLUDE_RE = re.compile(r"^(?:-include|sinclude|include)[ \t]+")
_UNSUPPORTED_DIRECTIVE_RE = re.compile(
    r"^(?:(?:override|private)[ \t]+)*"
    r"(?P<directive>export|unexport|undefine|vpath)"
    r"(?:[ \t]*$|[ \t]+[^:# \t])"
)
_DYNAMIC_MAKE_CALL_RE = re.compile(r"\$[({][ \t\f\v]*(?:eval|call)\b")
_RECIPEPREFIX_RE = re.compile(r"\.RECIPEPREFIX\b")
_PORTABLE_TOKEN_RE = re.compile(r"^[A-Za-z0-9_./-]+$")
_WINDOWS_RESERVED_NAMES: frozenset[str] = frozenset({
    "CON",
    "PRN",
    "AUX",
    "NUL",
    *(f"COM{i}" for i in range(1, 10)),
    *(f"LPT{i}" for i in range(1, 10)),
})
_MENTIONS_TARGET_RE = re.compile(r"\bTEST_DEFAULT_PATHS\b")
_PLAIN_ASSIGN_RE = re.compile(
    r"^TEST_DEFAULT_PATHS[ \t]*(?P<op>::=|:=|\?=|\+=|=)(?P<value>.*)$"
)
_ANY_VAR_ASSIGN_RE = re.compile(
    r"^(?:(?:override|export|private)[ \t]+)*"
    r"[^:#= \t]+[ \t]*(?::::=|::=|:=|\?=|\+=|!=|=)"
)
_RULE_HEADER_RE = re.compile(r"^[^#\t][^:=]*:")


def _to_ascii(text: str) -> str:
    """Escape non-ASCII characters so diagnostics stay strictly 0x00..0x7F."""
    return text.encode("ascii", errors="backslashreplace").decode("ascii")


def _is_link_or_junction(path: Path) -> bool:
    """Return True if ``path`` is a symlink or a Windows directory junction."""
    return path.is_symlink() or path.is_junction()


def _is_test_filename(filename: str) -> bool:
    """Return True if ``filename`` matches pytest discovery on POSIX or Windows."""
    if not filename.endswith(".py"):
        return False
    lowered = filename.lower()
    return lowered.startswith("test_") or lowered.endswith("_test.py")


def _lstat_entry(
    entry: Path,
    resolved_root: Path,
    errors: list[str],
) -> os.stat_result | None:
    """Return ``os.lstat(entry)`` or append a structured error on ``OSError``."""
    try:
        return os.lstat(entry)
    except OSError as exc:
        rel = entry.relative_to(resolved_root).as_posix()
        errors.append(f"unable to stat test entry {rel}: {exc}")
        return None


def _is_junction_entry(
    entry: Path,
    resolved_root: Path,
    errors: list[str],
) -> bool:
    """Return ``entry.is_junction()``, recording any ``OSError``."""
    try:
        return entry.is_junction()
    except OSError as exc:
        rel = entry.relative_to(resolved_root).as_posix()
        errors.append(f"unable to inspect test entry {rel}: {exc}")
        return False


def _validate_link_file(
    entry: Path,
    filename: str,
    resolved_root: Path,
    errors: list[str],
) -> bool:
    """Validate a symlinked file entry and report whether it is a test file."""
    rel = entry.relative_to(resolved_root).as_posix()
    try:
        target = entry.resolve(strict=True)
        target_stat = os.stat(target)
    except FileNotFoundError:
        errors.append(f"broken symlink under test/: {rel}")
        return False
    except (OSError, RuntimeError):
        errors.append(f"cyclic or unresolvable symlink under test/: {rel}")
        return False
    if not target.is_relative_to(resolved_root):
        errors.append(f"symlink under test/ escapes repository root: {rel}")
        return False
    return _is_test_filename(filename) and stat.S_ISREG(target_stat.st_mode)


def _walk_test_tree(
    resolved_root: Path,
    test_root: Path,
) -> tuple[list[Path], list[str]]:
    """Walk ``test_root`` once, collecting test files and layout/traversal errors."""
    discovered: list[Path] = []
    errors: list[str] = []

    def _on_walk_error(exc: OSError) -> None:
        raw_path = getattr(exc, "filename", None)
        if raw_path is not None:
            path_obj = Path(raw_path)
            label = (
                path_obj.relative_to(resolved_root).as_posix()
                if path_obj.is_relative_to(resolved_root)
                else path_obj.as_posix()
            )
            errors.append(f"unable to traverse test directory {label}: {exc}")
        else:
            errors.append(f"unable to traverse test directory: {exc}")

    for dirpath, dirnames, filenames in os.walk(
        test_root, followlinks=False, onerror=_on_walk_error
    ):
        current_dir = Path(dirpath)
        dirnames[:] = sorted(d for d in dirnames if d != "__pycache__")

        kept_dirs: list[str] = []
        for dirname in dirnames:
            entry = current_dir / dirname
            st = _lstat_entry(entry, resolved_root, errors)
            if st is None:
                continue
            if stat.S_ISLNK(st.st_mode) or _is_junction_entry(
                entry, resolved_root, errors
            ):
                rel = entry.relative_to(resolved_root).as_posix()
                errors.append(
                    f"unsupported directory symlink or junction under test/: {rel}"
                )
            else:
                kept_dirs.append(dirname)
        dirnames[:] = kept_dirs

        for filename in sorted(filenames):
            entry = current_dir / filename
            st = _lstat_entry(entry, resolved_root, errors)
            if st is None:
                continue
            if stat.S_ISLNK(st.st_mode) or _is_junction_entry(
                entry, resolved_root, errors
            ):
                if _validate_link_file(entry, filename, resolved_root, errors):
                    discovered.append(entry)
                continue
            if _is_test_filename(filename) and stat.S_ISREG(st.st_mode):
                discovered.append(entry)

    return (sorted(discovered), errors)


def iter_test_files(test_root: Path) -> list[Path]:
    """Return sorted pytest-discoverable files under ``test_root``.

    Parameters
    ----------
    test_root : Path
        Root directory of the test tree (typically ``<repo>/test``).

    Returns
    -------
    list[Path]
        Sorted list of unique ``test_*.py`` and ``*_test.py`` files,
        excluding ``__pycache__`` entries and directory symlinks/junctions.
    """
    discovered: list[Path] = []
    for dirpath, dirnames, filenames in os.walk(test_root, followlinks=False):
        current_dir = Path(dirpath)
        dirnames[:] = sorted(
            d
            for d in dirnames
            if d != "__pycache__" and not _is_link_or_junction(current_dir / d)
        )
        for filename in sorted(filenames):
            if not _is_test_filename(filename):
                continue
            entry = current_dir / filename
            if entry.is_file():
                discovered.append(entry)
    return sorted(discovered)


_MUTATING_LIST_METHODS: frozenset[str] = frozenset({
    "append",
    "clear",
    "extend",
    "insert",
    "pop",
    "remove",
    "reverse",
    "sort",
    "__iadd__",
    "__imul__",
})


def _direct_pytest_marker_name(node: ast.AST) -> str | None:
    """Return marker name when ``node`` is ``pytest.mark.<name>`` or ``mark.<name>``."""
    target = node.func if isinstance(node, ast.Call) else node
    if isinstance(target, ast.Attribute):
        parent = target.value
        if (isinstance(parent, ast.Attribute) and parent.attr == "mark") or (
            isinstance(parent, ast.Name) and parent.id == "mark"
        ):
            return target.attr
    return None


def _is_dynamic_mark_call(node: ast.AST) -> bool:
    """Return True for dynamic ``getattr(pytest.mark, ...)`` style expressions."""
    if not isinstance(node, ast.Call):
        return False
    if isinstance(node.func, ast.Name) and node.func.id == "getattr" and node.args:
        first = node.args[0]
        if (isinstance(first, ast.Attribute) and first.attr == "mark") or (
            isinstance(first, ast.Name) and first.id == "mark"
        ):
            return True
    return False


def _iter_assigned_names(target: ast.AST):
    """Yield every variable name written by assignment target ``target``."""
    if isinstance(target, ast.Name):
        yield target.id
    elif isinstance(target, (ast.Tuple, ast.List)):
        for elt in target.elts:
            yield from _iter_assigned_names(elt)
    elif isinstance(target, ast.Starred):
        yield from _iter_assigned_names(target.value)


def _stmt_targets_name(stmt: ast.stmt, name: str) -> bool:
    """Return True if ``stmt`` assigns, annotates, or augments ``name``."""
    if isinstance(stmt, ast.Assign):
        return any(name in set(_iter_assigned_names(t)) for t in stmt.targets)
    if isinstance(stmt, (ast.AnnAssign, ast.AugAssign)):
        return name in set(_iter_assigned_names(stmt.target))
    return False


def _is_pytest_param_call(node: ast.Call) -> bool:
    """Return True when ``node`` is a ``pytest.param(...)`` or ``param(...)`` call."""
    func = node.func
    if isinstance(func, ast.Name) and func.id == "param":
        return True
    return (
        isinstance(func, ast.Attribute)
        and func.attr == "param"
        and isinstance(func.value, ast.Name)
        and func.value.id == "pytest"
    )


def _collect_safe_load_nodes(tree: ast.Module) -> set[int]:
    """Return AST node ids of read-only ``Name`` loads permitted for marker constants."""
    safe: set[int] = set()
    for node in ast.walk(tree):
        if isinstance(node, ast.Call) and _is_pytest_param_call(node):
            for kw in node.keywords:
                if kw.arg == "marks" and isinstance(kw.value, ast.Name):
                    safe.add(id(kw.value))
        elif isinstance(node, (ast.FunctionDef, ast.AsyncFunctionDef, ast.ClassDef)):
            for dec in node.decorator_list:
                if isinstance(dec, ast.Name):
                    safe.add(id(dec))
    return safe


def _tainted_names_in_node(
    node: ast.AST,
    top_stmts: set[ast.stmt],
    safe_load_nodes: set[int],
) -> set[str]:
    """Return variable names mutated, reassigned outside top level, or escaped by ``node``."""
    names: set[str] = set()
    if isinstance(node, ast.Assign) and node not in top_stmts:
        for target in node.targets:
            names.update(_iter_assigned_names(target))
    elif (isinstance(node, ast.AnnAssign) and node not in top_stmts) or isinstance(
        node, ast.AugAssign
    ):
        names.update(_iter_assigned_names(node.target))
    elif isinstance(node, ast.Delete):
        for target in node.targets:
            names.update(_iter_assigned_names(target))
            if isinstance(target, ast.Subscript) and isinstance(target.value, ast.Name):
                names.add(target.value.id)
    elif (
        isinstance(node, ast.Call)
        and isinstance(node.func, ast.Attribute)
        and isinstance(node.func.value, ast.Name)
        and node.func.attr in _MUTATING_LIST_METHODS
    ):
        names.add(node.func.value.id)
    elif (
        isinstance(node, ast.Subscript)
        and isinstance(node.ctx, ast.Store)
        and isinstance(node.value, ast.Name)
    ):
        names.add(node.value.id)
    elif (
        isinstance(node, ast.Name)
        and isinstance(node.ctx, ast.Load)
        and id(node) not in safe_load_nodes
    ):
        names.add(node.id)
    return names


def _collect_mutated_or_escaped_names(tree: ast.Module) -> set[str]:
    """Return variable names mutated, deleted, reassigned outside top level, or escaped."""
    top_stmts = set(tree.body)
    safe_load_nodes = _collect_safe_load_nodes(tree)
    tainted: set[str] = set()
    for node in ast.walk(tree):
        tainted.update(_tainted_names_in_node(node, top_stmts, safe_load_nodes))
    return tainted


def _build_single_assign_env(tree: ast.Module) -> dict[str, ast.AST]:
    """Map immutable module-level constants assigned once to their RHS expression."""
    counts: dict[str, int] = {}
    values: dict[str, ast.AST] = {}
    for stmt in tree.body:
        if isinstance(stmt, ast.Assign):
            for target in stmt.targets:
                if isinstance(target, ast.Name):
                    counts[target.id] = counts.get(target.id, 0) + 1
                    values[target.id] = stmt.value
                else:
                    for name in _iter_assigned_names(target):
                        counts[name] = counts.get(name, 0) + 2
        elif (
            isinstance(stmt, ast.AnnAssign)
            and isinstance(stmt.target, ast.Name)
            and stmt.value is not None
        ):
            counts[stmt.target.id] = counts.get(stmt.target.id, 0) + 1
            values[stmt.target.id] = stmt.value
        elif isinstance(stmt, ast.AugAssign):
            for name in _iter_assigned_names(stmt.target):
                counts[name] = counts.get(name, 0) + 2
    tainted = _collect_mutated_or_escaped_names(tree)
    return {
        name: values[name]
        for name, count in counts.items()
        if count == 1 and name not in tainted
    }


def _is_empty_list_literal(node: ast.AST | None) -> bool:
    """Return True when ``node`` is an empty list literal ``[]``."""
    return isinstance(node, ast.List) and not node.elts


def _record_local_target_write(
    target: ast.AST,
    value: ast.AST | None,
    init_vars: set[str],
    invalid: set[str],
) -> None:
    """Track a single assignment target inside a function for local mark-list analysis."""
    if isinstance(target, ast.Name):
        if _is_empty_list_literal(value) and target.id not in init_vars:
            init_vars.add(target.id)
        else:
            invalid.add(target.id)
    elif isinstance(target, ast.Subscript) and isinstance(target.value, ast.Name):
        invalid.add(target.value.id)


def _collect_local_mark_lists(func_node: ast.AST) -> dict[str, list[ast.AST]]:
    """Collect local list vars initialised to ``[]`` and mutated only via ``.append(...)``."""
    init_vars: set[str] = set()
    invalid: set[str] = set()
    appended: dict[str, list[ast.AST]] = {}

    for node in ast.walk(func_node):
        if isinstance(node, ast.Assign):
            for target in node.targets:
                _record_local_target_write(target, node.value, init_vars, invalid)
        elif isinstance(node, ast.AnnAssign):
            _record_local_target_write(node.target, node.value, init_vars, invalid)
        elif isinstance(node, ast.AugAssign) and isinstance(node.target, ast.Name):
            invalid.add(node.target.id)
        elif (
            isinstance(node, ast.Call)
            and isinstance(node.func, ast.Attribute)
            and isinstance(node.func.value, ast.Name)
        ):
            var_name = node.func.value.id
            if node.func.attr == "append" and len(node.args) == 1 and not node.keywords:
                appended.setdefault(var_name, []).append(node.args[0])
            elif node.func.attr in _MUTATING_LIST_METHODS:
                invalid.add(var_name)

    return {name: appended.get(name, []) for name in init_vars if name not in invalid}


def _validate_marker_expr(
    node: ast.AST,
    *,
    mod_env: Mapping[str, ast.AST],
    local_lists: Mapping[str, list[ast.AST]],
    allow_refs: bool,
    seen: frozenset[str] = frozenset(),
) -> tuple[set[str], list[str]]:
    """Extract marker names and unsupported forms from a marker-bearing expression."""
    direct = _direct_pytest_marker_name(node)
    if direct is not None:
        return ({direct}, [])
    if isinstance(node, (ast.List, ast.Tuple, ast.Set)):
        names: set[str] = set()
        bad: list[str] = []
        for elt in node.elts:
            sub_names, sub_bad = _validate_marker_expr(
                elt,
                mod_env=mod_env,
                local_lists=local_lists,
                allow_refs=allow_refs,
                seen=seen,
            )
            names.update(sub_names)
            bad.extend(sub_bad)
        return (names, bad)
    if allow_refs and isinstance(node, ast.IfExp):
        b_names, b_bad = _validate_marker_expr(
            node.body,
            mod_env=mod_env,
            local_lists=local_lists,
            allow_refs=True,
            seen=seen,
        )
        o_names, o_bad = _validate_marker_expr(
            node.orelse,
            mod_env=mod_env,
            local_lists=local_lists,
            allow_refs=True,
            seen=seen,
        )
        return (b_names | o_names, b_bad + o_bad)
    if allow_refs and isinstance(node, ast.Name) and node.id not in seen:
        next_seen = seen | {node.id}
        if node.id in local_lists:
            names = set()
            bad = []
            for item_expr in local_lists[node.id]:
                sub_names, sub_bad = _validate_marker_expr(
                    item_expr,
                    mod_env=mod_env,
                    local_lists=local_lists,
                    allow_refs=True,
                    seen=next_seen,
                )
                names.update(sub_names)
                bad.extend(sub_bad)
            return (names, bad)
        if node.id in mod_env:
            return _validate_marker_expr(
                mod_env[node.id],
                mod_env=mod_env,
                local_lists={},
                allow_refs=True,
                seen=next_seen,
            )
    return (set(), [type(node).__name__])


def _validate_pytestmark_decl(node: ast.AST) -> tuple[set[str], list[str]]:
    """Validate strict pytest ``pytestmark`` grammar: one mark or a flat list of marks."""
    direct = _direct_pytest_marker_name(node)
    if direct is not None:
        return ({direct}, [])
    if isinstance(node, ast.List):
        names: set[str] = set()
        bad: list[str] = []
        for elt in node.elts:
            elt_name = _direct_pytest_marker_name(elt)
            if elt_name is not None:
                names.add(elt_name)
            else:
                bad.append(type(elt).__name__)
        return (names, bad)
    return (set(), [type(node).__name__])


def _extract_scope_pytestmark(stmts: list[ast.stmt]) -> tuple[set[str], list[str]]:
    """Validate and extract the single effective ``pytestmark`` in ``stmts``."""
    markers: set[str] = set()
    unsupported: list[str] = []
    decl_count = 0

    for stmt in stmts:
        if isinstance(stmt, ast.AugAssign) and _stmt_targets_name(stmt, "pytestmark"):
            unsupported.append("augassign-pytestmark")
        elif _stmt_targets_name(stmt, "pytestmark"):
            decl_count += 1
            if isinstance(stmt, ast.Assign) and not all(
                isinstance(t, ast.Name) for t in stmt.targets
            ):
                unsupported.append("destructured-pytestmark")
            else:
                value = (
                    stmt.value
                    if isinstance(stmt, (ast.Assign, ast.AnnAssign))
                    else None
                )
                if value is None:
                    unsupported.append("empty-pytestmark-annotation")
                else:
                    names, bad = _validate_pytestmark_decl(value)
                    markers.update(names)
                    unsupported.extend(bad)
        elif not isinstance(stmt, ast.ClassDef):
            for nested in ast.walk(stmt):
                if isinstance(nested, ast.stmt) and _stmt_targets_name(
                    nested, "pytestmark"
                ):
                    unsupported.append("conditional-pytestmark")

    if decl_count > 1:
        unsupported.append("reassigned-pytestmark")
    return (markers, unsupported)


def _has_pytestmark_mutation_or_escape(tree: ast.AST) -> bool:
    """Return True if ``pytestmark`` is read, aliased, mutated in place, or deleted."""
    for node in ast.walk(tree):
        if (
            isinstance(node, ast.Name)
            and node.id == "pytestmark"
            and isinstance(node.ctx, (ast.Load, ast.Del))
        ):
            return True
    return False


def _inspect_decorator_expr(
    decorator: ast.AST,
    mod_env: Mapping[str, ast.AST],
) -> tuple[set[str], list[str]]:
    """Extract applied marker name(s) or reject dynamic marker-producing decorators."""
    direct = _direct_pytest_marker_name(decorator)
    if direct is not None:
        return ({direct}, [])
    if isinstance(decorator, ast.Name) and decorator.id in mod_env:
        bound = _direct_pytest_marker_name(mod_env[decorator.id])
        return ({bound}, []) if bound is not None else (set(), [])

    # Inspect chained call/attribute heads such as `@getattr(pytest.mark, "physics")()`
    # or `@pytest.mark.physics.with_args()` without walking ordinary test-data arguments.
    cur: ast.AST = decorator
    while isinstance(cur, (ast.Call, ast.Attribute)):
        if _is_dynamic_mark_call(cur):
            return (set(), ["dynamic-mark-decorator"])
        head_mark = _direct_pytest_marker_name(cur)
        if head_mark is not None:
            return ({head_mark}, [])
        cur = cur.func if isinstance(cur, ast.Call) else cur.value
    return (set(), [])


def _inspect_param_marks_in_scope(
    root: ast.AST,
    *,
    mod_env: Mapping[str, ast.AST],
    local_lists: Mapping[str, list[ast.AST]],
    dec_markers: set[str],
    unsupported: list[str],
) -> None:
    """Inspect ``pytest.param(..., marks=...)`` calls directly inside ``root``."""
    stack: list[ast.AST] = list(ast.iter_child_nodes(root))
    while stack:
        node = stack.pop()
        if isinstance(node, (ast.FunctionDef, ast.AsyncFunctionDef)):
            # Recurse into nested functions with their own local list bindings.
            nested_lists = _collect_local_mark_lists(node)
            _inspect_param_marks_in_scope(
                node,
                mod_env=mod_env,
                local_lists=nested_lists,
                dec_markers=dec_markers,
                unsupported=unsupported,
            )
            continue
        if isinstance(node, ast.Call) and _is_pytest_param_call(node):
            for kw in node.keywords:
                if kw.arg == "marks":
                    names, bad = _validate_marker_expr(
                        kw.value,
                        mod_env=mod_env,
                        local_lists=local_lists,
                        allow_refs=True,
                    )
                    dec_markers.update(names)
                    if bad:
                        unsupported.append(f"dynamic-param-marks({','.join(bad)})")
        stack.extend(ast.iter_child_nodes(node))


def inspect_file_axis_markers(
    source: str,
    *,
    tree: ast.Module | None = None,
) -> tuple[set[str], set[str], set[str], str | None, list[str]]:
    """Inspect module-level and nested primary/retired axis markers in Python source.

    Returns
    -------
    tuple[set[str], set[str], set[str], str | None, list[str]]
        ``(mod_axes, dec_axes, retired_axes, syntax_error, unsupported_forms)``
        where ``mod_axes`` are primary axes referenced in module-level
        ``pytestmark``, ``dec_axes`` are primary axes referenced in
        class-level ``pytestmark``, class/function decorators, or
        ``pytest.param(..., marks=...)`` calls, ``retired_axes`` reports any
        retired axis markers in ``RETIRED_AXIS_MARKERS``, ``syntax_error``
        holds any ``SyntaxError`` message, and ``unsupported_forms`` records
        dynamic, reassigned, mutated, aliased, or conditional marker
        declarations.
    """
    if tree is None:
        try:
            tree = ast.parse(source)
        except SyntaxError as exc:
            return (set(), set(), set(), exc.msg or "invalid syntax", [])

    mod_env = _build_single_assign_env(tree)
    mod_markers, unsupported = _extract_scope_pytestmark(tree.body)
    if _has_pytestmark_mutation_or_escape(tree):
        unsupported.append("mutated-or-aliased-pytestmark")

    dec_markers: set[str] = set()
    for node in ast.walk(tree):
        if isinstance(node, (ast.FunctionDef, ast.AsyncFunctionDef, ast.ClassDef)):
            for decorator in node.decorator_list:
                d_names, d_bad = _inspect_decorator_expr(decorator, mod_env)
                dec_markers.update(d_names)
                unsupported.extend(d_bad)
        if isinstance(node, ast.ClassDef):
            cls_markers, cls_bad = _extract_scope_pytestmark(node.body)
            dec_markers.update(cls_markers)
            unsupported.extend(cls_bad)

    _inspect_param_marks_in_scope(
        tree,
        mod_env=mod_env,
        local_lists={},
        dec_markers=dec_markers,
        unsupported=unsupported,
    )

    return (
        mod_markers & AXIS_MARKERS,
        dec_markers & AXIS_MARKERS,
        (mod_markers | dec_markers) & RETIRED_AXIS_MARKERS,
        None,
        unsupported,
    )


def _check_regular_file_axis(
    rel_posix: str,
    mod_axes: set[str],
    dec_axes: set[str],
    retired_axes: set[str],
) -> str | None:
    """Validate a non-auto-applied test file's primary dependency-axis marker."""
    error: str | None = None
    if retired_axes:
        error = (
            f"{rel_posix}: uses retired axis marker(s) "
            f"({', '.join(sorted(retired_axes))}); "
            f"declare exactly one primary axis marker ({', '.join(sorted(AXIS_MARKERS))})"
        )
    elif not mod_axes:
        error = (
            f"{rel_posix}: missing primary axis marker; declare exactly one of "
            f"{', '.join(sorted(AXIS_MARKERS))} at module level"
        )
    elif len(mod_axes) > 1:
        error = (
            f"{rel_posix}: declares multiple primary axis markers "
            f"({', '.join(sorted(mod_axes))}); declare exactly one"
        )
    else:
        declared = next(iter(mod_axes))
        extra_dec = sorted(dec_axes - mod_axes)
        if extra_dec:
            error = (
                f"{rel_posix}: declares conflicting decorator axis marker(s) "
                f"({', '.join(extra_dec)}); module axis is `{declared}`"
            )
    return error


def check_file_axis_markers(
    rel_posix: str,
    source: str,
    *,
    auto_applied: bool = False,
    tree: ast.Module | None = None,
) -> str | None:
    """Validate a single test file's primary dependency-axis marker declaration.

    Returns ``None`` when the file satisfies the single-axis contract, or an
    ASCII-safe error string explaining the violation.
    """
    mod_axes, dec_axes, retired_axes, syntax_error, unsupported = (
        inspect_file_axis_markers(source, tree=tree)
    )
    if syntax_error is not None:
        return f"{rel_posix}: syntax error ({syntax_error})"
    if unsupported:
        forms = ", ".join(sorted(set(unsupported)))
        return (
            f"{rel_posix}: unsupported dynamic marker expression ({forms}); "
            "declare explicit pytest.mark.<name> literals"
        )

    if auto_applied:
        bad_auto = sorted(mod_axes | dec_axes | retired_axes)
        if bad_auto:
            return (
                f"{rel_posix}: auto-applied directory file must not declare explicit "
                f"or retired axis markers ({', '.join(bad_auto)})"
            )
        return None

    return _check_regular_file_axis(rel_posix, mod_axes, dec_axes, retired_axes)


def file_has_valid_axis_marker(
    source: str,
    *,
    rel_posix: str = "",
) -> bool:
    """Return ``True`` when ``source`` satisfies the single-axis marker rule."""
    return check_file_axis_markers(rel_posix, source) is None


def is_auto_applied(rel: Path) -> bool:
    """Return whether ``rel`` inherits its nature marker from a conftest hook.

    Parameters
    ----------
    rel : Path
        Repository-relative path to a test file.

    Returns
    -------
    bool
        ``True`` when ``rel`` starts with any prefix in ``AUTO_APPLIED_DIRS``.
    """
    rel_posix = rel.as_posix()
    return any(rel_posix.startswith(prefix) for prefix in AUTO_APPLIED_DIRS)


def expected_wave3_dir(primary_axis: str, *, is_e2e: bool = False) -> str:
    """Return the Wave 3 top-level test directory for ``primary_axis`` and ``e2e``.

    Optional helper hook for Wave 3 (#2368); not enforced by ``main()`` until
    files move into ``test/{tooling,unit,native,physics,e2e}/``.

    Parameters
    ----------
    primary_axis : str
        Primary dependency axis in ``AXIS_MARKERS``.
    is_e2e : bool, optional
        Whether the test file carries the ``e2e`` marker (default ``False``).

    Returns
    -------
    str
        Expected Wave 3 directory prefix (for example ``"test/unit"`` or
        ``"test/e2e"``).
    """
    if primary_axis not in AXIS_MARKERS:
        raise ValueError(
            f"unknown primary axis {primary_axis!r}; expected one of {sorted(AXIS_MARKERS)}"
        )
    return "test/e2e" if is_e2e else f"test/{primary_axis}"


def check_wave3_directory_bijection(
    rel_posix: str,
    primary_axis: str,
    *,
    is_e2e: bool = False,
) -> str | None:
    """Check whether ``rel_posix`` matches its Wave 3 axis-bijection directory.

    Optional non-enforced helper hook for Wave 3 (#2368). Returns ``None`` when
    ``rel_posix`` lies under :func:`expected_wave3_dir`, or an ASCII diagnostic
    otherwise.

    Parameters
    ----------
    rel_posix : str
        Repository-relative POSIX path to a test file.
    primary_axis : str
        Primary dependency axis in ``AXIS_MARKERS``.
    is_e2e : bool, optional
        Whether the test file carries the ``e2e`` marker (default ``False``).

    Returns
    -------
    str | None
        ``None`` when the path matches the Wave 3 bijection, else a diagnostic.
    """
    expected = expected_wave3_dir(primary_axis, is_e2e=is_e2e)
    normalised = rel_posix.replace("\\", "/")
    while normalised.startswith("./"):
        normalised = normalised[2:]
    if normalised.startswith(f"{expected}/"):
        return None
    marker_desc = f"{primary_axis}+e2e" if is_e2e else primary_axis
    return (
        f"{normalised}: Wave 3 directory bijection expects '{expected}/' "
        f"for marker '{marker_desc}'"
    )


def _has_odd_trailing_backslashes(line: str) -> bool:
    """Return True when ``line`` ends with an odd count of backslashes."""
    trailing = len(line) - len(line.rstrip("\\"))
    return trailing % 2 == 1


def _split_make_words(value: str) -> list[str]:
    """Split on GNU Make ASCII blanks (space and tab) only."""
    return [token for token in re.split(r"[ \t]+", value) if token]


def _join_makefile_continuations(text: str) -> list[str]:
    """Join GNU Make physical-newline continuations respecting backslash parity."""
    logical_lines: list[str] = []
    buffer = ""
    in_continuation = False
    raw_parts = text.split("\n")
    last_idx = len(raw_parts) - 1
    for idx, raw_part in enumerate(raw_parts):
        has_newline = idx < last_idx
        raw_line = (
            raw_part[:-1] if has_newline and raw_part.endswith("\r") else raw_part
        )
        if has_newline and _has_odd_trailing_backslashes(raw_line):
            part = raw_line[:-1]
            if in_continuation:
                trimmed = part.lstrip(_MAKE_WHITESPACE)
                buffer = f"{buffer} {trimmed}" if buffer else trimmed
            else:
                buffer = part
            in_continuation = True
        elif in_continuation:
            trimmed = raw_line.lstrip(_MAKE_WHITESPACE)
            joined = f"{buffer} {trimmed}" if buffer else trimmed
            logical_lines.append(joined)
            buffer = ""
            in_continuation = False
        else:
            logical_lines.append(raw_line)
    return logical_lines


def _validate_relative_token(token: str, source_label: str) -> str:
    """Validate and normalise a portable relative POSIX path token."""
    if not _PORTABLE_TOKEN_RE.fullmatch(token):
        raise ValueError(
            f"{source_label} contains unsupported path characters: {token}"
        )
    if token.startswith("/") or Path(token).is_absolute():
        raise ValueError(f"{source_label} contains absolute path: {token}")
    path_token = Path(token)
    if ".." in path_token.parts:
        raise ValueError(f"{source_label} contains parent traversal: {token}")
    for part in path_token.parts:
        if (
            part.endswith(".")
            or part.split(".", 1)[0].upper() in _WINDOWS_RESERVED_NAMES
        ):
            raise ValueError(
                f"{source_label} contains Windows-reserved path component: {token}"
            )
    normalised = path_token.as_posix()
    if normalised in {"", "."}:
        raise ValueError(f"{source_label} contains invalid path token: {token}")
    return normalised


def _split_makefile_code_and_inline_recipe(
    stripped: str,
    *,
    is_assignment: bool,
) -> tuple[str, str | None]:
    """Split a non-recipe line at its first unescaped ``#`` or inline rule ``;``."""
    for idx, ch in enumerate(stripped):
        if ch == "#":
            backslashes = idx - len(stripped[:idx].rstrip("\\"))
            if backslashes % 2 == 0:
                return (stripped[:idx], None)
        elif ch == ";" and not is_assignment and _RULE_HEADER_RE.match(stripped[:idx]):
            return (stripped[:idx], stripped[idx + 1 :])
    return (stripped, None)


def _reject_unsupported_makefile_line(code: str, *, is_assignment: bool) -> None:
    """Reject top-level Make directives or expansions that can mutate variables."""
    if any((ord(ch) < 0x20 and ch != "\t") or ch == "\x7f" for ch in code):
        raise ValueError(
            "Makefile contains unsupported control character: "
            f"{code.strip(_MAKE_WHITESPACE)}"
        )
    if _INCLUDE_RE.match(code):
        raise ValueError(
            "Makefile include directives are unsupported when parsing "
            "TEST_DEFAULT_PATHS"
        )
    if _DEFINE_DIRECTIVE_RE.match(code):
        raise ValueError(
            "Makefile define blocks are unsupported when parsing TEST_DEFAULT_PATHS"
        )
    if _COND_DIRECTIVE_RE.match(code):
        raise ValueError(
            "Makefile conditionals are unsupported when parsing TEST_DEFAULT_PATHS"
        )
    directive_match = _UNSUPPORTED_DIRECTIVE_RE.match(code)
    if directive_match is not None:
        directive = directive_match.group("directive")
        raise ValueError(
            f"Makefile {directive} directives are unsupported when parsing "
            f"TEST_DEFAULT_PATHS: {code.strip(_MAKE_WHITESPACE)}"
        )
    if _RECIPEPREFIX_RE.search(code):
        raise ValueError(
            "Makefile .RECIPEPREFIX is unsupported when parsing TEST_DEFAULT_PATHS"
        )
    if "$" in code:
        raise ValueError(
            "Makefile variable reference or expansion is unsupported when parsing "
            f"TEST_DEFAULT_PATHS: {code.strip()}"
        )
    if not is_assignment and _RULE_HEADER_RE.match(code):
        _, after_colon = code.split(":", 1)
        if "=" in after_colon:
            raise ValueError(
                "Makefile target-specific variable assignments are unsupported "
                f"when parsing TEST_DEFAULT_PATHS: {code.strip(_MAKE_WHITESPACE)}"
            )


def _apply_makefile_target_line(
    raw_line: str,
    code: str,
    raw_tokens: list[str],
    found: bool,
    *,
    var_name: str = "TEST_DEFAULT_PATHS",
    plain_assign_re: re.Pattern[str] = _PLAIN_ASSIGN_RE,
) -> tuple[list[str], bool]:
    """Validate and apply one non-recipe line referencing ``var_name``."""
    if raw_line.startswith("\t"):
        raise ValueError(
            f"{var_name} uses unsupported tab-indented construct outside a recipe"
        )
    match = plain_assign_re.match(code)
    if match is None:
        raise ValueError(
            f"{var_name} uses unsupported Make construct: {code.strip()}"
        )
    value = match.group("value")
    if "$" in value:
        raise ValueError(
            f"{var_name} contains unsupported Make variable reference: "
            f"{value.strip()}"
        )
    op = match.group("op")
    tokens = _split_make_words(value)
    if op in {":=", "::=", "="}:
        return (tokens, True)
    if op == "?=":
        return (raw_tokens, True) if found else (tokens, True)
    return ([*raw_tokens, *tokens], True)


def _parse_makefile_path_var(
    makefile_path: Path,
    var_name: str,
    *,
    required: bool = True,
) -> list[str] | None:
    """Parse a literal path-list variable ``var_name`` directly from a ``Makefile``."""
    mentions_re = (
        _MENTIONS_TARGET_RE
        if var_name == "TEST_DEFAULT_PATHS"
        else re.compile(rf"\b{re.escape(var_name)}\b")
    )
    plain_assign_re = (
        _PLAIN_ASSIGN_RE
        if var_name == "TEST_DEFAULT_PATHS"
        else re.compile(
            rf"^{re.escape(var_name)}[ \t]*(?P<op>::=|:=|\?=|\+=|=)(?P<value>.*)$"
        )
    )
    with makefile_path.open("r", encoding="utf-8", newline="") as handle:
        text = handle.read()
    found = False
    raw_tokens: list[str] = []
    in_rule = False

    for line in _join_makefile_continuations(text):
        if line.startswith("\t") and in_rule:
            if _DYNAMIC_MAKE_CALL_RE.search(line):
                raise ValueError(
                    "Makefile eval/call inside recipe is unsupported when parsing "
                    f"{var_name}: {line.strip()}"
                )
            continue

        stripped = line.lstrip(_MAKE_WHITESPACE)
        if not stripped or stripped.startswith("#"):
            continue

        is_assignment = bool(_ANY_VAR_ASSIGN_RE.match(stripped))
        code, inline_recipe = _split_makefile_code_and_inline_recipe(
            stripped, is_assignment=is_assignment
        )
        if inline_recipe is not None and _DYNAMIC_MAKE_CALL_RE.search(inline_recipe):
            raise ValueError(
                "Makefile eval/call inside inline recipe is unsupported when "
                f"parsing {var_name}: {stripped}"
            )
        _reject_unsupported_makefile_line(code, is_assignment=is_assignment)

        if mentions_re.search(code):
            raw_tokens, found = _apply_makefile_target_line(
                line,
                code,
                raw_tokens,
                found,
                var_name=var_name,
                plain_assign_re=plain_assign_re,
            )
            in_rule = False
            continue

        if is_assignment:
            in_rule = False
        elif _RULE_HEADER_RE.match(code) and not line.startswith("\t"):
            in_rule = True
        else:
            in_rule = False

    if not found:
        if not required:
            return None
        raise ValueError(f"{var_name} assignment not found in {makefile_path.name}")
    if not raw_tokens:
        raise ValueError(f"{var_name} is empty in {makefile_path.name}")

    return [_validate_relative_token(token, var_name) for token in raw_tokens]


def parse_makefile_test_default_paths(
    makefile_path: Path,
    *,
    test_root: Path | None = None,
) -> list[str]:
    """Parse active default test paths directly from a ``Makefile``.

    Returns ``TEST_WAVE3_DEFAULT_PATHS`` when the inspected ``test/`` tree
    (``test_root`` or ``makefile_path.parent / "test"``) is in the Wave 3
    layout and ``TEST_WAVE3_DEFAULT_PATHS`` is declared; otherwise returns
    ``TEST_DEFAULT_PATHS``.

    Parameters
    ----------
    makefile_path : Path
        Path to the repository ``Makefile``.
    test_root : Path | None, optional
        Explicit ``test/`` directory used to determine layout; defaults to the
        neighbouring ``makefile_path.parent / "test"`` directory.

    Returns
    -------
    list[str]
        Normalised repository-relative POSIX paths declared for the active
        layout in ``makefile_path``.

    Raises
    ------
    ValueError
        If ``TEST_DEFAULT_PATHS`` (or ``TEST_WAVE3_DEFAULT_PATHS`` when active)
        is missing, empty, uses unsupported Make syntax (conditionals, variable
        references, ``include``, ``eval``, ``call``, ``define``, ``export``,
        ``unexport``, ``undefine``, ``vpath``, ``.RECIPEPREFIX``, directive
        prefixes, ``:::=``/``!=``, target-specific assignments, computed
        variable names, or tab-indented assignments outside a recipe), or
        contains an invalid path token.
    """
    default_paths = _parse_makefile_path_var(
        makefile_path, "TEST_DEFAULT_PATHS", required=True
    )
    assert default_paths is not None
    effective_test_root = (
        test_root if test_root is not None else makefile_path.parent / "test"
    )
    if _detect_test_tree_layout(effective_test_root) == "wave3":
        wave3_paths = parse_makefile_wave3_default_paths(makefile_path)
        if wave3_paths is not None:
            return wave3_paths
    return default_paths


def parse_makefile_wave3_default_paths(makefile_path: Path) -> list[str] | None:
    """Parse optional ``TEST_WAVE3_DEFAULT_PATHS`` directly from a ``Makefile``."""
    return _parse_makefile_path_var(
        makefile_path, "TEST_WAVE3_DEFAULT_PATHS", required=False
    )


def _subdir_has_test_files(subdir: Path) -> bool:
    """Return True if ``subdir`` is a non-link directory holding any test module."""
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
            if not _is_test_filename(filename):
                continue
            candidate = current_dir / filename
            if not _is_link_or_junction(candidate) and candidate.is_file():
                return True
    return False


def _detect_test_tree_layout(test_root: Path) -> str | None:
    """Detect whether ``test_root`` holds the legacy or Wave 3 directory layout."""
    if _is_link_or_junction(test_root) or not test_root.is_dir():
        return None
    has_legacy_tests = any(
        _subdir_has_test_files(test_root / d) for d in _LEGACY_ONLY_SUBDIRS
    ) or any(
        child.is_file()
        and not _is_link_or_junction(child)
        and _is_test_filename(child.name)
        for child in test_root.iterdir()
    )
    has_wave3_tests = any(
        _subdir_has_test_files(test_root / d) for d in _WAVE3_ONLY_SUBDIRS
    )
    has_wave3_dir = any(
        (test_root / d).is_dir() and not _is_link_or_junction(test_root / d)
        for d in _WAVE3_ONLY_SUBDIRS
    )
    if has_legacy_tests and not has_wave3_dir:
        return "legacy"
    if has_wave3_tests and not has_legacy_tests:
        return "wave3"
    if not has_legacy_tests and not has_wave3_tests:
        has_legacy_dir = any(
            (test_root / d).is_dir() and not _is_link_or_junction(test_root / d)
            for d in _LEGACY_ONLY_SUBDIRS
        )
        if has_legacy_dir and not has_wave3_dir:
            return "legacy"
        if has_wave3_dir and not has_legacy_dir:
            return "wave3"
    return None


def _is_covered_by_lane(
    rel_path: Path,
    covered_files: set[Path],
    covered_dirs: set[Path],
) -> bool:
    """Return True if ``rel_path`` matches a covered file or directory."""
    if rel_path in covered_files:
        return True
    return any(rel_path.is_relative_to(directory) for directory in covered_dirs)


def _collect_covered_lanes(
    resolved_root: Path,
    resolved_test_root: Path,
    default_paths: list[str],
    peripheral_dirs: tuple[str, ...],
) -> tuple[list[str], set[Path], set[Path]]:
    """Validate default and peripheral lane entries and return covered sets."""
    errors: list[str] = []
    covered_files: set[Path] = set()
    covered_dirs: set[Path] = set()

    for entry in default_paths:
        raw_candidate = resolved_root / entry
        try:
            raw_stat = os.lstat(raw_candidate)
            is_link_or_junc = (
                stat.S_ISLNK(raw_stat.st_mode) or raw_candidate.is_junction()
            )
            candidate = raw_candidate.resolve(strict=True)
            target_stat = os.stat(candidate)
        except FileNotFoundError:
            errors.append(f"TEST_DEFAULT_PATHS entry does not exist: {entry}")
            continue
        except (OSError, RuntimeError) as exc:
            errors.append(
                f"TEST_DEFAULT_PATHS entry cannot be inspected ({entry}): {exc}"
            )
            continue
        if stat.S_ISDIR(target_stat.st_mode) and is_link_or_junc:
            errors.append(
                f"TEST_DEFAULT_PATHS entry is a directory symlink or junction: {entry}"
            )
            continue
        if not candidate.is_relative_to(resolved_root):
            errors.append(f"TEST_DEFAULT_PATHS entry escapes repository root: {entry}")
            continue
        if not candidate.is_relative_to(resolved_test_root):
            errors.append(f"TEST_DEFAULT_PATHS entry is outside test/: {entry}")
            continue
        rel_entry = Path(entry)
        if stat.S_ISREG(target_stat.st_mode):
            covered_files.add(rel_entry)
        elif stat.S_ISDIR(target_stat.st_mode):
            covered_dirs.add(rel_entry)
        else:
            errors.append(
                f"TEST_DEFAULT_PATHS entry is neither a file nor directory: {entry}"
            )

    for peripheral in peripheral_dirs:
        try:
            norm_peripheral = _validate_relative_token(
                peripheral, "PERIPHERAL_TEST_DIRS"
            )
        except ValueError as exc:
            errors.append(str(exc))
            continue
        covered_dirs.add(Path(norm_peripheral))

    return (errors, covered_files, covered_dirs)


def _check_lane_coverage(
    repo_root: Path,
    *,
    makefile_path: Path | None = None,
    test_root: Path | None = None,
    peripheral_dirs: tuple[str, ...] = PERIPHERAL_TEST_DIRS,
) -> tuple[list[Path], list[str], list[str]]:
    """Walk ``test_root`` once and return ``(test_files, errors, orphans)``."""
    resolved_root = repo_root.resolve()
    raw_test_root = test_root if test_root is not None else resolved_root / "test"
    if _is_link_or_junction(raw_test_root):
        rel_test_root = (
            raw_test_root.relative_to(resolved_root).as_posix()
            if raw_test_root.is_relative_to(resolved_root)
            else raw_test_root.name
        )
        return ([], [f"unsupported directory symlink or junction: {rel_test_root}"], [])

    resolved_test_root = raw_test_root.resolve()
    if not resolved_test_root.is_relative_to(resolved_root):
        return (
            [],
            [f"test root escapes repository root: {raw_test_root.as_posix()}"],
            [],
        )

    discovered_files, walk_errors = _walk_test_tree(resolved_root, resolved_test_root)

    makefile = (
        makefile_path if makefile_path is not None else resolved_root / "Makefile"
    )
    if not makefile.is_file():
        return (
            discovered_files,
            [*walk_errors, f"Makefile not found at {makefile.as_posix()}"],
            [],
        )

    try:
        default_paths = _parse_makefile_path_var(
            makefile, "TEST_DEFAULT_PATHS", required=True
        )
        assert default_paths is not None
        wave3_paths = parse_makefile_wave3_default_paths(makefile)
    except (OSError, UnicodeError, ValueError) as exc:
        return (discovered_files, [*walk_errors, str(exc)], [])

    active_paths = (
        wave3_paths
        if wave3_paths is not None
        and _detect_test_tree_layout(resolved_test_root) == "wave3"
        else default_paths
    )
    errors, covered_files, covered_dirs = _collect_covered_lanes(
        resolved_root, resolved_test_root, active_paths, peripheral_dirs
    )
    errors.extend(walk_errors)

    orphans: list[str] = []
    for path in discovered_files:
        rel = path.relative_to(resolved_root)
        if not _is_covered_by_lane(rel, covered_files, covered_dirs):
            orphans.append(rel.as_posix())

    return (discovered_files, errors, orphans)


def find_orphan_test_files(
    repo_root: Path,
    *,
    makefile_path: Path | None = None,
    test_root: Path | None = None,
    peripheral_dirs: tuple[str, ...] = PERIPHERAL_TEST_DIRS,
) -> tuple[list[str], list[str]]:
    """Find test files outside ``Makefile`` ``TEST_DEFAULT_PATHS`` and peripheral dirs.

    Parameters
    ----------
    repo_root : Path
        Repository root directory.
    makefile_path : Path | None, optional
        Explicit ``Makefile`` path; defaults to ``repo_root / "Makefile"``.
    test_root : Path | None, optional
        Explicit test directory to scan; defaults to ``repo_root / "test"``.
    peripheral_dirs : tuple[str, ...], optional
        Documented peripheral test directories intentionally omitted from
        ``TEST_DEFAULT_PATHS``.

    Returns
    -------
    tuple[list[str], list[str]]
        ``(errors, orphans)`` where ``errors`` describes ``Makefile`` parse,
        symlink/junction, traversal, or invalid-path failures and ``orphans``
        lists uncovered test files as POSIX paths relative to ``repo_root``.
    """
    _, errors, orphans = _check_lane_coverage(
        repo_root,
        makefile_path=makefile_path,
        test_root=test_root,
        peripheral_dirs=peripheral_dirs,
    )
    return (errors, orphans)


DEFAULT_AST_BASELINE_REL = "scripts/lint/test_ast_guards_baseline.json"
AST_BASELINE_SCHEMA_VERSION = 1
DEFAULT_E2E_COMMAND_CAP = 10
_MAX_PARAM_COMBOS = 256
SUEWS_CLI_COMMANDS = frozenset({
    "suews", "suews-validate", "suews-mcp", "suews-engine",
    "suews-convert", "suews-run", "suews-schema", "suews-inspect",
})  # fmt: skip
_AST_BASELINE_KEYS = frozenset({
    "schema_version", "parametrised_simulation", "unmarked_e2e", "e2e_command_caps",
})  # fmt: skip
_SUBPROC_CALLS = frozenset({"run", "Popen", "check_output", "check_call"})
_PY_EXE_RE = re.compile(r"^(?:python(?:\d+(?:\.\d+)?)?|py)$")
_WIN_SFX_RE = re.compile(r"\.(?:exe|cmd|bat)$")
_ENGINE_LOCATOR_RE = re.compile(
    r"(?:^|_)(?:locate|find|resolve|get)(?:_suews)?_engine|suews_engine"
)
_ENGINE_FIXTURE_NAMES = frozenset({"suews_engine_binary", "suews_engine_bin"})
_PY_VAL_FLAGS = frozenset({"-W", "-X", "--check-hash-based-pycs"})
_NON_SIM_NAMES = frozenset({
    "subprocess", "asyncio", "runner", "cli_runner", "click_runner", "pytest", "proc",
})  # fmt: skip
_NON_SIM_CTORS = frozenset({"CliRunner", "SimpleNamespace", "MagicMock", "Mock"})
_SIM_FACTORIES = frozenset({
    "from_sample_data", "from_state", "from_checkpoint", "from_yaml", "from_dict",
})  # fmt: skip
_FUNC_NODES = (ast.FunctionDef, ast.AsyncFunctionDef)


class AstGuardScan:
    """Aggregated syntactic AST guard findings across a repository test tree."""

    def __init__(self) -> None:
        self.parametrised_simulation: dict[str, int] = {}
        self.unmarked_e2e: dict[str, list[str]] = {}
        self.e2e_command_counts: dict[str, int] = {}
        self.scan_errors: list[str] = []


def _assign_pair(node: ast.AST) -> tuple[list[str], ast.AST | None]:
    """Return ``(target_names, value)`` for ``Assign`` or ``AnnAssign``."""
    if isinstance(node, ast.Assign):
        return ([t.id for t in node.targets if isinstance(t, ast.Name)], node.value)
    if isinstance(node, ast.AnnAssign) and isinstance(node.target, ast.Name):
        return ([node.target.id], node.value)
    return ([], None)


def _norm_base(token: str) -> str:
    """Return lowercased executable basename without Windows script suffixes."""
    return _WIN_SFX_RE.sub(
        "", token.strip().replace("\\", "/").rsplit("/", 1)[-1].lower()
    )


def _is_sim_expr(
    node: ast.AST, sims: set[str], non_sim: set[str], *, ctor_only: bool = False
) -> bool:
    """Return True if ``node`` syntactically represents a ``SUEWSSimulation``."""
    if isinstance(node, ast.Call):
        f = node.func
        if isinstance(f, ast.Name) and f.id in {"SUEWSSimulation", "from_sample_data"}:
            return True
        if isinstance(f, ast.Attribute):
            own = getattr(f.value, "id", getattr(f.value, "attr", ""))
            if f.attr == "SUEWSSimulation" or (
                f.attr in _SIM_FACTORIES and own == "SUEWSSimulation"
            ):
                return True
        if (
            not ctor_only
            and node.args
            and getattr(f, "id", getattr(f, "attr", "")) == "deepcopy"
        ):
            return _is_sim_expr(node.args[0], sims, non_sim)
        return False
    if ctor_only or not isinstance(node, ast.Name) or node.id in non_sim:
        return False
    lo = node.id.lower()
    return (
        node.id in sims
        or lo in {"sim", "simulation"}
        or lo.startswith(("sim_", "simulation_"))
        or lo.endswith(("_sim", "_simulation"))
    )


def _py_mod_cmd(tokens: list[str | None]) -> set[str]:
    """Scan Python interpreter args for ``-m supy...`` or ``-m suews_mcp...``."""
    i, mod = 0, None
    while i < len(tokens):
        tok = tokens[i]
        if tok is None or tok == "-c" or not tok.startswith("-"):
            break
        if tok.startswith("-m"):
            mod = tok[2:] or (tokens[i + 1] if i + 1 < len(tokens) else None)
            break
        i += 2 if tok in _PY_VAL_FLAGS else 1
    if mod and (mod == "supy" or mod.startswith("supy.")):
        return {"suews"}
    if mod and (mod == "suews_mcp" or mod.startswith("suews_mcp.")):
        return {"suews-mcp"}
    return set()


def _seq_items(node: ast.AST, env: Mapping[str, ast.AST], depth: int = 0):
    """Flatten literal list/tuple, ``+``, and ``*starred`` command expressions."""
    if depth > 4:
        return None
    if isinstance(node, (ast.List, ast.Tuple)):
        out: list[ast.AST] = []
        for e in node.elts:
            if isinstance(e, ast.Starred):
                sub = _seq_items(e.value, env, depth + 1)
                out.extend(sub if sub is not None else [e.value])
            else:
                out.append(e)
        return out
    if isinstance(node, ast.BinOp) and isinstance(node.op, ast.Add):
        lt = _seq_items(node.left, env, depth + 1)
        rt = _seq_items(node.right, env, depth + 1)
        return [
            *(lt if lt is not None else [node.left]),
            *(rt if rt is not None else [node.right]),
        ]
    return (
        _seq_items(env[node.id], env, depth + 1)
        if isinstance(node, ast.Name) and node.id in env
        else None
    )


def _unwrap(node: ast.AST) -> ast.AST:
    """Unwrap ``str(x)``, ``os.fspath(x)``, and ``Path(x)`` syntactically."""
    while isinstance(node, ast.Call) and len(node.args) == 1:
        if getattr(node.func, "id", getattr(node.func, "attr", "")) not in {
            "str",
            "fspath",
            "Path",
        }:
            break
        node = node.args[0]
    return node


def _cli_from_str(text: str, *, is_token: bool = False) -> set[str]:
    """Classify a literal executable token or shell command string."""
    if is_token:
        base = _norm_base(text)
        return {base} if base in SUEWS_CLI_COMMANDS else set()
    try:
        parts = shlex.split(text)
    except ValueError:
        parts = text.split()
    fb = _norm_base(parts[0]) if parts else ""
    if fb in SUEWS_CLI_COMMANDS:
        return {fb}
    return _py_mod_cmd(list(parts[1:])) if _PY_EXE_RE.fullmatch(fb) else set()


def _child_stmt_blocks(stmt: ast.stmt) -> list[list[ast.stmt]]:
    """Return nested statement lists owned by a compound statement."""
    blocks: list[list[ast.stmt]] = []
    for attr in ("body", "orelse", "finalbody"):
        if sub := getattr(stmt, attr, None):
            blocks.append(sub)
    for h in getattr(stmt, "handlers", ()):
        blocks.append(h.body)
    for c in getattr(stmt, "cases", ()):
        blocks.append(c.body)
    return blocks


def _stmt_calls(stmt: ast.stmt) -> list[ast.Call]:
    """Collect ``ast.Call`` nodes in ``stmt``'s direct expressions (source order)."""
    calls: list[ast.Call] = []
    stack: list[ast.AST] = list(
        reversed([
            ch
            for ch in ast.iter_child_nodes(stmt)
            if not isinstance(ch, (ast.stmt, ast.excepthandler, ast.match_case))
        ])
    )
    while stack:
        node = stack.pop()
        if isinstance(node, ast.Call):
            calls.append(node)
        if not isinstance(node, (*_FUNC_NODES, ast.ClassDef)):
            stack.extend(reversed(list(ast.iter_child_nodes(node))))
    return calls


def _stmt_yield_values(stmt: ast.stmt) -> list[ast.AST]:
    """Collect ``Return``/``Yield`` values directly inside ``stmt``."""
    if isinstance(stmt, ast.Return) and stmt.value is not None:
        return [stmt.value]
    vals: list[ast.AST] = []
    stack: list[ast.AST] = list(
        reversed([
            ch
            for ch in ast.iter_child_nodes(stmt)
            if not isinstance(ch, (ast.stmt, ast.excepthandler, ast.match_case))
        ])
    )
    while stack:
        node = stack.pop()
        if isinstance(node, ast.Yield) and node.value is not None:
            vals.append(node.value)
        if not isinstance(node, (*_FUNC_NODES, ast.ClassDef)):
            stack.extend(reversed(list(ast.iter_child_nodes(node))))
    return vals


def _record_import(
    stmt: ast.stmt, sub_mods: set[str], sub_direct: set[str], async_mods: set[str]
) -> None:
    """Update subprocess/asyncio import alias sets from one import statement."""
    if isinstance(stmt, ast.Import):
        for a in stmt.names:
            if a.name == "subprocess":
                sub_mods.add(a.asname or "subprocess")
            elif a.name == "asyncio":
                async_mods.add(a.asname or "asyncio")
    elif isinstance(stmt, ast.ImportFrom) and stmt.module == "subprocess":
        sub_direct.update(
            a.asname or a.name for a in stmt.names if a.name in _SUBPROC_CALLS
        )


def _bind_call_args(
    fn: ast.FunctionDef | ast.AsyncFunctionDef, call: ast.Call
) -> tuple[dict[str, ast.AST], dict[str, ast.AST]]:
    """Bind call args and parameter defaults into ``(explicit, defaults)``."""
    pos = [*fn.args.posonlyargs, *fn.args.args]
    pad = len(pos) - len(fn.args.defaults)
    defaults: dict[str, ast.AST] = {
        p.arg: d for p, d in zip(pos[pad:], fn.args.defaults) if d is not None
    }
    for p, d in zip(fn.args.kwonlyargs, fn.args.kw_defaults):
        if d is not None:
            defaults[p.arg] = d
    explicit: dict[str, ast.AST] = {p.arg: v for p, v in zip(pos, call.args)}
    if fn.args.vararg is not None and not any(
        isinstance(a, ast.Starred) for a in call.args[: len(pos)]
    ):
        explicit[fn.args.vararg.arg] = ast.Tuple(
            elts=list(call.args[len(pos) :]), ctx=ast.Load()
        )
    kw_names = {p.arg for p in (*fn.args.args, *fn.args.kwonlyargs)}
    for k in call.keywords:
        if k.arg in kw_names:
            explicit[k.arg] = k.value
    return (explicit, {k: v for k, v in defaults.items() if k not in explicit})


def _is_non_sim_expr(node: ast.AST, non_sim: set[str]) -> bool:
    """Return True if ``node`` syntactically denotes an excluded non-sim stub."""
    if isinstance(node, ast.Name):
        return node.id in non_sim
    if isinstance(node, ast.Call):
        fnm = getattr(node.func, "id", getattr(node.func, "attr", ""))
        if fnm in _NON_SIM_CTORS:
            return True
        if fnm == "deepcopy" and node.args:
            return _is_non_sim_expr(node.args[0], non_sim)
    return False


def _resolve_scalar_exe(expr: ast.AST, env: Mapping[str, ast.AST]) -> ast.AST | None:
    """Resolve ``expr`` to a scalar interpreter/string AST node if syntactic."""
    cur = _unwrap(expr)
    seen: set[str] = set()
    while isinstance(cur, ast.Name) and cur.id in env and cur.id not in seen:
        seen.add(cur.id)
        cur = _unwrap(env[cur.id])
    if isinstance(cur, ast.Constant) and isinstance(cur.value, str):
        return cur
    if (
        getattr(cur, "attr", None) == "executable"
        and getattr(getattr(cur, "value", None), "id", None) == "sys"
    ):
        return cur
    return None


def _resolve_arg_ast(expr: ast.AST, env: Mapping[str, ast.AST]) -> ast.AST | None:
    """Resolve ``expr`` to a syntactic scalar or literal sequence AST node."""
    if (scalar := _resolve_scalar_exe(expr, env)) is not None:
        return scalar
    if (seq := _seq_items(expr, env)) is not None:
        elts: list[ast.expr] = []
        for e in seq:
            s = _resolve_scalar_exe(e, env)
            if isinstance(s, ast.expr):
                elts.append(s)
            elif isinstance(e, ast.Constant):
                elts.append(e)
            else:
                return None
        return ast.List(elts=elts, ctx=ast.Load())
    return None


def _assign_cli_binding(
    env: dict[str, ast.AST],
    senv: dict[str, set[str]],
    tgts: list[str],
    val: ast.AST,
    resolved: set[str],
) -> None:
    """Record a local assignment snapshot without lazy alias drift."""
    snap = _resolve_arg_ast(val, env)
    if snap is None:
        snap = env.get(val.id) if isinstance(val, ast.Name) else val
    for t in tgts:
        if resolved:
            senv[t] = set(resolved)
            env.pop(t, None)
        else:
            senv.pop(t, None)
            if snap is not None:
                env[t] = snap
            else:
                env.pop(t, None)


def _branch_blocks(
    stmt: ast.stmt,
) -> tuple[list[list[ast.stmt]], list[ast.stmt]] | None:
    """Return ``(exclusive_branches, finally_tail)`` for branching statements."""
    if isinstance(stmt, ast.If):
        return ([stmt.body, stmt.orelse] if stmt.orelse else [stmt.body, []], [])
    if isinstance(stmt, ast.Match):
        blocks = [c.body for c in stmt.cases]
        if not any(
            isinstance(c.pattern, ast.MatchAs) and c.pattern.pattern is None
            for c in stmt.cases
        ):
            blocks.append([])
        return (blocks, [])
    if isinstance(stmt, (ast.Try, ast.TryStar)):
        branches = [[*stmt.body, *stmt.orelse], *(h.body for h in stmt.handlers)]
        return (branches, list(stmt.finalbody))
    return None


def _merge_branch_envs(
    env: dict[str, ast.AST],
    senv: dict[str, set[str]],
    orig_env: Mapping[str, ast.AST],
    branch_envs: list[dict[str, ast.AST]],
    branch_senvs: list[dict[str, set[str]]],
) -> None:
    """Merge branch ``senv`` authoritatively and invalidate superseded ``env`` bindings."""
    merged_senv: dict[str, set[str]] = {}
    for bs in branch_senvs:
        for k, v in bs.items():
            if v:
                merged_senv.setdefault(k, set()).update(v)
    senv.clear()
    senv.update(merged_senv)
    for k in set(orig_env) | {name for be in branch_envs for name in be}:
        if not any(be.get(k) is not orig_env.get(k) for be in branch_envs):
            continue
        vals = [be[k] for be in branch_envs if k in be]
        if (len(vals) == len(branch_envs) and all(v is vals[0] for v in vals)) or (
            k not in orig_env and len(vals) == 1 and k not in merged_senv
        ):
            env[k] = vals[0]
        else:
            env.pop(k, None)


def _helper_sim_sets(
    h: ast.FunctionDef | ast.AsyncFunctionDef,
    call: ast.Call,
    sims: set[str],
    non_sim: set[str],
) -> tuple[frozenset[str], frozenset[str]]:
    """Classify bound helper parameters into ``(sim_params, non_sim_params)``."""
    explicit, defaults = _bind_call_args(h, call)
    hs: set[str] = set()
    h_non: set[str] = set()
    for pname, v in (*explicit.items(), *defaults.items()):
        is_exp = pname in explicit
        if _is_sim_expr(v, sims if is_exp else set(), non_sim if is_exp else set()):
            hs.add(pname)
        elif _is_non_sim_expr(v, non_sim if is_exp else set()):
            h_non.add(pname)
    return (frozenset(hs), frozenset(h_non))


def _canon_cli_ast(node: ast.AST) -> ast.AST:
    """Collapse CLI-irrelevant literal values into semantic equivalence classes."""
    if isinstance(node, ast.Constant):
        if not isinstance(node.value, str):
            return ast.Constant(value=None)
        s = node.value
        if (
            s == "-c"
            or s.startswith("-m")
            or _cli_from_str(s, is_token=True)
            or _cli_from_str(s, is_token=False)
            or _py_mod_cmd(["-m", s])
        ):
            out: ast.AST = node
        elif s in _PY_VAL_FLAGS:
            out = ast.Constant(value="-W")
        elif s.startswith("-"):
            out = ast.Constant(value="-_")
        elif _PY_EXE_RE.fullmatch(_norm_base(s)):
            out = ast.Constant(value="python")
        else:
            out = ast.Constant(value="__other__")
        return out
    if isinstance(node, (ast.List, ast.Tuple)):
        return ast.List(
            elts=[_canon_cli_ast(e) for e in node.elts],
            ctx=ast.Load(),
        )
    return node


def _collect_mod_non_sim(tree: ast.Module, base_non_sim: set[str]) -> set[str]:
    """Collect module-level non-sim stub bindings not rebound or declared global."""
    non_sim: set[str] = set()
    tainted: set[str] = set()
    for stmt in tree.body:
        if isinstance(stmt, (ast.Assign, ast.AnnAssign)):
            tgts, val = _assign_pair(stmt)
            if val is not None and _is_non_sim_expr(val, base_non_sim | non_sim):
                non_sim.update(t for t in tgts if t not in tainted)
            else:
                tainted.update(tgts)
                non_sim.difference_update(tgts)
        elif isinstance(stmt, ast.Delete):
            names = [t.id for t in stmt.targets if isinstance(t, ast.Name)]
            tainted.update(names)
            non_sim.difference_update(names)
        elif isinstance(stmt, (*_FUNC_NODES, ast.ClassDef)):
            for n in ast.walk(stmt):
                if isinstance(n, ast.Global):
                    tainted.update(n.names)
                    non_sim.difference_update(n.names)
        elif _child_stmt_blocks(stmt):
            for n in ast.walk(stmt):
                if isinstance(n, (ast.Assign, ast.AnnAssign)):
                    t2, _ = _assign_pair(n)
                    tainted.update(t2)
                    non_sim.difference_update(t2)
    return non_sim


class _FileAstScanner:
    """Syntactic single-module scanner for ``parametrised_simulation`` and ``e2e``."""

    def __init__(self, tree: ast.Module) -> None:
        self.tree = tree
        self.mark_env = _build_single_assign_env(tree)
        self.sub_mods: set[str] = set()
        self.sub_direct: set[str] = set()
        async_mods: set[str] = set()
        self.mod_env: dict[str, ast.AST] = {}
        self.helpers: dict[str, ast.FunctionDef | ast.AsyncFunctionDef] = {}
        fixtures: list[ast.FunctionDef | ast.AsyncFunctionDef] = []
        for s in tree.body:
            _record_import(s, self.sub_mods, self.sub_direct, async_mods)
            if isinstance(s, (ast.Assign, ast.AnnAssign)):
                tgts, val = _assign_pair(s)
                if val is not None:
                    self.mod_env.update(dict.fromkeys(tgts, val))
            elif isinstance(s, _FUNC_NODES):
                decs = [
                    d.func if isinstance(d, ast.Call) else d for d in s.decorator_list
                ]
                if any(
                    getattr(d, "attr", getattr(d, "id", "")) == "fixture" for d in decs
                ):
                    fixtures.append(s)
                elif not s.name.startswith("test"):
                    self.helpers[s.name] = s
        self.non_sim_mods = self.sub_mods | async_mods
        self.mod_non_sim = _collect_mod_non_sim(tree, self.non_sim_mods)
        self.fix_cmds: dict[str, set[str]] = {}
        for fx in fixtures:
            if cs := self._collect_return_cmds(
                fx.body, dict(self.mod_env), {}, frozenset(), 0, include_yield=True
            ):
                self.fix_cmds[fx.name] = cs

    def has_e2e_decorator(self, decs: list[ast.expr]) -> bool:
        """Return True if any decorator applies ``pytest.mark.e2e`` (including aliases)."""
        return any("e2e" in _inspect_decorator_expr(d, self.mark_env)[0] for d in decs)

    @staticmethod
    def _parse_argnames(node: ast.AST | None) -> tuple[list[str], bool]:
        if isinstance(node, ast.Constant) and isinstance(node.value, str):
            has_trailing_comma = node.value.rstrip().endswith(",")
            names = [p.strip() for p in node.value.split(",") if p.strip()]
            return (names, len(names) == 1 and not has_trailing_comma)
        if isinstance(node, (ast.List, ast.Tuple)):
            names = [
                e.value.strip()
                for e in node.elts
                if isinstance(e, ast.Constant)
                and isinstance(e.value, str)
                and e.value.strip()
            ]
            return (names, False)
        return ([], False)

    def _param_rows(
        self,
        names: list[str],
        elts: list[ast.expr],
        ind: set[str],
        *,
        force_tuple: bool = True,
    ) -> dict[
        tuple[object, ...],
        tuple[dict[str, frozenset[str]], dict[str, ast.AST], set[int]],
    ]:
        """Group unique syntactic parameter-row bindings and their row indices."""
        rows_out: dict[
            tuple[object, ...],
            tuple[dict[str, frozenset[str]], dict[str, ast.AST], set[int]],
        ] = {}
        for row_idx, el in enumerate(elts):
            if isinstance(el, ast.Call) and _is_pytest_param_call(el):
                cols = list(el.args)
            elif force_tuple:
                cols = [el]
            elif isinstance(el, (ast.List, ast.Tuple)):
                cols = list(el.elts)
            else:
                continue
            r_cmds: dict[str, frozenset[str]] = {}
            r_asts: dict[str, ast.AST] = {}
            for name, val in zip(names, cols):
                if name in ind:
                    continue
                cmds = frozenset(self.resolve_cli(val, self.mod_env, {}))
                if cmds:
                    r_cmds[name] = cmds
                elif (arg_ast := _resolve_arg_ast(val, self.mod_env)) is not None:
                    r_asts[name] = arg_ast
            if not r_cmds and not r_asts:
                continue
            key = (
                tuple((k, tuple(sorted(v))) for k, v in sorted(r_cmds.items())),
                tuple((k, ast.dump(v)) for k, v in sorted(r_asts.items())),
            )
            entry = rows_out.get(key)
            if entry is None:
                rows_out[key] = (r_cmds, r_asts, {row_idx})
            else:
                entry[2].add(row_idx)
        return rows_out

    @staticmethod
    def _indirect_names(node: ast.AST | None, names: list[str]) -> set[str]:
        if isinstance(node, ast.Constant) and node.value is True:
            return set(names)
        if isinstance(node, (ast.List, ast.Tuple)):
            return {
                e.value
                for e in node.elts
                if isinstance(e, ast.Constant) and isinstance(e.value, str)
            }
        return set()

    def parametrize_info(self, decs: list[ast.expr]):
        """Extract ``(is_parametrised, total_items, dec_dims, direct_params)``."""
        is_param, count = False, 1
        dec_dims = []
        direct_params: set[str] = set()
        for d in decs:
            if (
                not isinstance(d, ast.Call)
                or _direct_pytest_marker_name(d) != "parametrize"
            ):
                continue
            is_param = True
            kws = {k.arg: k.value for k in d.keywords if k.arg}
            anames = kws.get("argnames", d.args[0] if d.args else None)
            if isinstance(anames, ast.Name):
                anames = self.mod_env.get(anames.id, anames)
            avals = kws.get("argvalues", d.args[1] if len(d.args) > 1 else None)
            names, force_tuple = self._parse_argnames(anames)
            ind = self._indirect_names(kws.get("indirect"), names)
            direct_params.update(n for n in names if n not in ind)
            if isinstance(avals, ast.Name):
                avals = self.mod_env.get(avals.id, avals)
            if not isinstance(avals, (ast.List, ast.Tuple, ast.Set)) or not avals.elts:
                continue
            dim = len(avals.elts)
            count *= dim
            if not names:
                continue
            if rows := self._param_rows(
                names, list(avals.elts), ind, force_tuple=force_tuple
            ):
                dec_dims.append((dim, rows))
        return (is_param, count, dec_dims, direct_params)

    def _walk_sim_branches(
        self,
        stmt: ast.stmt,
        sims: set[str],
        non_sim: set[str],
        hop: bool,
    ) -> int:
        """Scan mutually exclusive branches from copies and merge conservatively."""
        split = _branch_blocks(stmt)
        if split is None:
            total = 0
            for block in _child_stmt_blocks(stmt):
                total += self._walk_sim_stmts(block, sims, non_sim, hop)
            return total
        blocks, tail = split
        orig_sims, orig_non = set(sims), set(non_sim)
        total = 0
        union_sims: set[str] = set()
        inter_non: set[str] | None = None
        for block in blocks:
            b_sims, b_non = set(orig_sims), set(orig_non)
            total += self._walk_sim_stmts(block, b_sims, b_non, hop)
            union_sims |= b_sims
            inter_non = b_non if inter_non is None else (inter_non & b_non)
        sims.clear()
        sims.update(union_sims)
        non_sim.clear()
        non_sim.update((inter_non or set()) - union_sims)
        if tail:
            total += self._walk_sim_stmts(tail, sims, non_sim, hop)
        return total

    def _walk_sim_stmts(
        self,
        stmts: list[ast.stmt],
        sims: set[str],
        non_sim: set[str],
        hop: bool,
    ) -> int:
        """Walk statements in source order counting simulation calls."""
        total = 0
        for stmt in stmts:
            if isinstance(stmt, (*_FUNC_NODES, ast.ClassDef)):
                continue
            loc_sub: set[str] = set()
            loc_async: set[str] = set()
            _record_import(stmt, loc_sub, set(), loc_async)
            non_sim.update(loc_sub | loc_async)
            sims.difference_update(loc_sub | loc_async)
            for c in _stmt_calls(stmt):
                f = c.func
                fnm = getattr(f, "id", getattr(f, "attr", ""))
                sd = fnm == "from_sample_data" and (
                    isinstance(f, ast.Name)
                    or _is_sim_expr(c, sims, non_sim, ctor_only=True)
                )
                run = (
                    isinstance(f, ast.Attribute)
                    and f.attr == "run"
                    and _is_sim_expr(f.value, sims, non_sim)
                )
                if sd or run:
                    total += 1
                elif hop and isinstance(f, ast.Name) and f.id in self.helpers:
                    h = self.helpers[f.id]
                    hs, h_non = _helper_sim_sets(h, c, sims, non_sim)
                    total += self.count_sim_calls(
                        h.body, hs, h_non, False, masked=frozenset(self._param_names(h))
                    )
            tgts, val = _assign_pair(stmt)
            if val is not None and tgts:
                if _is_sim_expr(val, sims, non_sim):
                    sims.update(tgts)
                    non_sim.difference_update(tgts)
                elif _is_non_sim_expr(val, non_sim):
                    non_sim.update(tgts)
                    sims.difference_update(tgts)
                else:
                    sims.difference_update(tgts)
                    non_sim.difference_update(
                        t for t in tgts if t not in _NON_SIM_NAMES
                    )
            if _child_stmt_blocks(stmt):
                total += self._walk_sim_branches(stmt, sims, non_sim, hop)
        return total

    def count_sim_calls(
        self,
        body: list[ast.stmt],
        init: frozenset[str] = frozenset(),
        init_non_sim: frozenset[str] = frozenset(),
        hop: bool = True,
        *,
        masked: frozenset[str] = frozenset(),
    ) -> int:
        """Count syntactic ``from_sample_data`` and simulation ``.run()`` calls."""
        sims = set(init)
        non_sim = (
            set(_NON_SIM_NAMES)
            | self.non_sim_mods
            | (self.mod_non_sim - masked)
            | set(init_non_sim)
        ) - sims
        return self._walk_sim_stmts(body, sims, non_sim, hop)

    @staticmethod
    def _is_explicit_literal_cmd(expr: ast.AST, env: Mapping[str, ast.AST]) -> bool:
        """Return True if ``expr`` starts with a literal executable or sys.executable."""
        cur = _unwrap(expr)
        seen: set[str] = set()
        while isinstance(cur, ast.Name) and cur.id in env and cur.id not in seen:
            seen.add(cur.id)
            cur = _unwrap(env[cur.id])
        if isinstance(cur, ast.Constant) and isinstance(cur.value, str):
            return True
        if seq := _seq_items(cur, env):
            f0 = _unwrap(seq[0])
            while isinstance(f0, ast.Name) and f0.id in env and f0.id not in seen:
                seen.add(f0.id)
                f0 = _unwrap(env[f0.id])
            if isinstance(f0, ast.Constant) and isinstance(f0.value, str):
                return True
            if (
                getattr(f0, "attr", None) == "executable"
                and getattr(getattr(f0, "value", None), "id", None) == "sys"
            ):
                return True
        return False

    def _collect_return_cmds(
        self,
        stmts: list[ast.stmt],
        env: dict[str, ast.AST],
        senv: dict[str, set[str]],
        seen: frozenset[str],
        depth: int,
        *,
        include_yield: bool = False,
        unresolved: list[bool] | None = None,
    ) -> set[str]:
        """Walk statements in source order collecting returned/yielded CLI commands."""
        out: set[str] = set()
        for stmt in stmts:
            if isinstance(stmt, (*_FUNC_NODES, ast.ClassDef)):
                continue
            vals = (
                _stmt_yield_values(stmt)
                if include_yield
                else (
                    [stmt.value]
                    if isinstance(stmt, ast.Return) and stmt.value is not None
                    else []
                )
            )
            for rv in vals:
                res = self.resolve_cli(rv, env, senv, seen, depth)
                out |= res
                if (
                    unresolved is not None
                    and not res
                    and not self._is_explicit_literal_cmd(rv, env)
                ):
                    unresolved[0] = True
            tgts, val = _assign_pair(stmt)
            if val is not None and tgts:
                resolved = self.resolve_cli(val, env, senv, seen, depth)
                _assign_cli_binding(env, senv, tgts, val, resolved)
            if blocks := _child_stmt_blocks(stmt):
                orig_env, orig_senv = dict(env), {k: set(v) for k, v in senv.items()}
                b_envs: list[dict[str, ast.AST]] = []
                b_senvs: list[dict[str, set[str]]] = []
                if isinstance(stmt, ast.If) and not stmt.orelse:
                    blocks = [stmt.body, []]
                for block in blocks:
                    b_env = dict(orig_env)
                    b_senv = {k: set(v) for k, v in orig_senv.items()}
                    out |= self._collect_return_cmds(
                        block,
                        b_env,
                        b_senv,
                        seen,
                        depth,
                        include_yield=include_yield,
                        unresolved=unresolved,
                    )
                    b_envs.append(b_env)
                    b_senvs.append(b_senv)
                _merge_branch_envs(env, senv, orig_env, b_envs, b_senvs)
        return out

    @staticmethod
    def _param_names(fn: ast.FunctionDef | ast.AsyncFunctionDef) -> set[str]:
        names = {
            p.arg for p in (*fn.args.posonlyargs, *fn.args.args, *fn.args.kwonlyargs)
        }
        if fn.args.vararg is not None:
            names.add(fn.args.vararg.arg)
        if fn.args.kwarg is not None:
            names.add(fn.args.kwarg.arg)
        return names

    def _bind_helper_scope(
        self,
        h: ast.FunctionDef | ast.AsyncFunctionDef,
        call: ast.Call,
        env: Mapping[str, ast.AST],
        senv: Mapping[str, set[str]],
        seen: frozenset[str],
        depth: int,
    ) -> tuple[dict[str, ast.AST], dict[str, set[str]]]:
        """Build an isolated ``(henv, hsenv)`` for a 1-hop helper call."""
        masked = self._param_names(h)
        henv = {k: v for k, v in self.mod_env.items() if k not in masked}
        hsenv: dict[str, set[str]] = {k: set() for k in masked}
        explicit, defaults = _bind_call_args(h, call)
        for k, v in explicit.items():
            hsenv[k] = self.resolve_cli(v, env, senv, seen, depth)
            if not hsenv[k] and (arg_ast := _resolve_arg_ast(v, env)) is not None:
                henv[k] = arg_ast
        for k, v in defaults.items():
            hsenv[k] = self.resolve_cli(v, self.mod_env, {}, seen, depth)
            if (
                not hsenv[k]
                and (arg_ast := _resolve_arg_ast(v, self.mod_env)) is not None
            ):
                henv[k] = arg_ast
        return (henv, hsenv)

    def _resolve_helper_cli(
        self,
        nm: str,
        call: ast.Call,
        env: Mapping[str, ast.AST],
        senv: Mapping[str, set[str]],
        seen: frozenset[str],
        depth: int,
    ) -> set[str]:
        h = self.helpers[nm]
        nxt = seen | {nm}
        henv, hsenv = self._bind_helper_scope(h, call, env, senv, nxt, depth + 1)
        unresolved = [False]
        out = self._collect_return_cmds(
            h.body, henv, hsenv, nxt, depth + 1, unresolved=unresolved
        )
        if not out and unresolved[0] and _ENGINE_LOCATOR_RE.search(nm.lower()):
            return {"suews-engine"}
        return out

    def resolve_cli(
        self,
        expr: ast.AST,
        env: Mapping[str, ast.AST],
        senv: Mapping[str, set[str]],
        seen: frozenset[str] = frozenset(),
        depth: int = 0,
        *,
        is_token: bool = False,
    ) -> set[str]:
        """Syntactically resolve SUEWS CLI command names invoked by ``expr``."""
        if depth > 6:
            return set()
        expr, out = _unwrap(expr), set()
        if isinstance(expr, ast.Constant) and isinstance(expr.value, str):
            out = _cli_from_str(expr.value, is_token=is_token)
        elif seq := _seq_items(expr, env):
            f0 = _unwrap(seq[0])
            f0_seen = set(seen)
            while isinstance(f0, ast.Name) and f0.id in env and f0.id not in f0_seen:
                f0_seen.add(f0.id)
                f0 = _unwrap(env[f0.id])
            is_sys = (
                getattr(f0, "attr", None) == "executable"
                and getattr(getattr(f0, "value", None), "id", None) == "sys"
            )
            is_py = isinstance(f0, ast.Constant) and isinstance(f0.value, str)
            if is_sys or (is_py and _PY_EXE_RE.fullmatch(_norm_base(f0.value))):
                rest = [
                    s.value
                    if isinstance(s := _resolve_scalar_exe(e, env), ast.Constant)
                    and isinstance(s.value, str)
                    else None
                    for e in seq[1:]
                ]
                out = _py_mod_cmd(rest)
            else:
                out = self.resolve_cli(
                    seq[0], env, senv, seen, depth + 1, is_token=True
                )
        elif isinstance(expr, ast.Name) and expr.id not in seen:
            if expr.id in senv:
                out = {
                    b
                    for v in senv[expr.id]
                    if (b := _norm_base(v)) in SUEWS_CLI_COMMANDS
                }
            elif expr.id in _ENGINE_FIXTURE_NAMES:
                out = {"suews-engine"}
            if expr.id in env:
                out |= self.resolve_cli(
                    env[expr.id],
                    env,
                    senv,
                    seen | {expr.id},
                    depth + 1,
                    is_token=is_token,
                )
        elif isinstance(expr, ast.Call):
            nm = getattr(expr.func, "id", getattr(expr.func, "attr", ""))
            if nm in {"resolve_suews_cli_command", "which"}:
                kw_arg = "route" if nm == "resolve_suews_cli_command" else "cmd"
                a0 = (
                    expr.args[0]
                    if expr.args
                    else next((k.value for k in expr.keywords if k.arg == kw_arg), None)
                )
                out = (
                    self.resolve_cli(a0, env, senv, seen, depth + 1, is_token=True)
                    if a0 is not None
                    else ({"suews"} if nm == "resolve_suews_cli_command" else set())
                )
            elif nm in self.helpers and nm not in seen:
                out = self._resolve_helper_cli(nm, expr, env, senv, seen, depth)
            elif _ENGINE_LOCATOR_RE.search(nm.lower()):
                out = {"suews-engine"}
        return out

    def _walk_subproc_branches(
        self,
        stmt: ast.stmt,
        env: dict[str, ast.AST],
        senv: dict[str, set[str]],
        sub_mods: set[str],
        sub_direct: set[str],
        hop: bool,
    ) -> set[str]:
        """Scan sibling branches from copies and merge CLI bindings conservatively."""
        split = _branch_blocks(stmt)
        if split is None:
            cmds: set[str] = set()
            for block in _child_stmt_blocks(stmt):
                cmds |= self._walk_subproc_stmts(
                    block, env, senv, sub_mods, sub_direct, hop
                )
            return cmds
        blocks, tail = split
        orig_env = dict(env)
        orig_senv = {k: set(v) for k, v in senv.items()}
        orig_imports = (set(sub_mods), set(sub_direct))
        cmds = set()
        b_envs: list[dict[str, ast.AST]] = []
        b_senvs: list[dict[str, set[str]]] = []
        for block in blocks:
            b_env = dict(orig_env)
            b_senv = {k: set(v) for k, v in orig_senv.items()}
            b_imports = (set(orig_imports[0]), set(orig_imports[1]))
            cmds |= self._walk_subproc_stmts(
                block, b_env, b_senv, b_imports[0], b_imports[1], hop
            )
            sub_mods |= b_imports[0]
            sub_direct |= b_imports[1]
            b_envs.append(b_env)
            b_senvs.append(b_senv)
        _merge_branch_envs(env, senv, orig_env, b_envs, b_senvs)
        if tail:
            cmds |= self._walk_subproc_stmts(tail, env, senv, sub_mods, sub_direct, hop)
        return cmds

    def _walk_subproc_stmts(
        self,
        stmts: list[ast.stmt],
        env: dict[str, ast.AST],
        senv: dict[str, set[str]],
        sub_mods: set[str],
        sub_direct: set[str],
        hop: bool,
    ) -> set[str]:
        """Walk statements in source order collecting subprocess SUEWS CLI commands."""
        cmds: set[str] = set()
        for stmt in stmts:
            if isinstance(stmt, (*_FUNC_NODES, ast.ClassDef)):
                continue
            _record_import(stmt, sub_mods, sub_direct, set())
            for n in _stmt_calls(stmt):
                f = n.func
                sub_attr = isinstance(f, ast.Attribute) and f.attr in _SUBPROC_CALLS
                is_sub = (isinstance(f, ast.Name) and f.id in sub_direct) or (
                    sub_attr and getattr(f.value, "id", None) in sub_mods
                )
                if is_sub:
                    arg = (
                        n.args[0]
                        if n.args
                        else next(
                            (k.value for k in n.keywords if k.arg == "args"), None
                        )
                    )
                    if arg is not None:
                        cmds |= self.resolve_cli(arg, env, senv)
                elif hop and isinstance(f, ast.Name) and f.id in self.helpers:
                    h = self.helpers[f.id]
                    henv, hsenv = self._bind_helper_scope(
                        h, n, env, senv, frozenset(), 0
                    )
                    cmds |= self._walk_subproc_stmts(
                        h.body,
                        henv,
                        hsenv,
                        set(self.sub_mods),
                        set(self.sub_direct),
                        False,
                    )
            tgts, val = _assign_pair(stmt)
            if val is not None and tgts:
                resolved = self.resolve_cli(val, env, senv)
                _assign_cli_binding(env, senv, tgts, val, resolved)
            if _child_stmt_blocks(stmt):
                cmds |= self._walk_subproc_branches(
                    stmt, env, senv, sub_mods, sub_direct, hop
                )
        return cmds

    def find_subproc_cmds(
        self,
        body: list[ast.stmt],
        senv: Mapping[str, set[str]],
        hop: bool = True,
        *,
        masked: frozenset[str] = frozenset(),
        env_overrides: Mapping[str, ast.AST] | None = None,
    ) -> set[str]:
        """Return SUEWS CLI commands invoked via ``subprocess`` in ``body`` (1-hop)."""
        env = {k: v for k, v in self.mod_env.items() if k not in masked}
        if env_overrides:
            env.update(env_overrides)
        return self._walk_subproc_stmts(
            body,
            env,
            {k: set(v) for k, v in senv.items()},
            set(self.sub_mods),
            set(self.sub_direct),
            hop,
        )

    def iter_tests(self):
        """Yield ``(func, qualname, class_decorators, class_e2e)`` for collected tests."""
        for s in self.tree.body:
            if isinstance(s, _FUNC_NODES) and s.name.startswith("test"):
                yield (s, s.name, [], False)
            elif isinstance(s, ast.ClassDef):
                exp = None
                for st in s.body:
                    tgts, val = _assign_pair(st)
                    if (
                        "__test__" in tgts
                        and isinstance(val, ast.Constant)
                        and isinstance(val.value, bool)
                    ):
                        exp = val.value
                if exp is False or (exp is None and not s.name.startswith("Test")):
                    continue
                cmarks, _ = _extract_scope_pytestmark(s.body)
                ce2e = "e2e" in cmarks or self.has_e2e_decorator(s.decorator_list)
                for m in s.body:
                    if isinstance(m, _FUNC_NODES) and m.name.startswith("test"):
                        yield (m, f"{s.name}.{m.name}", s.decorator_list, ce2e)

    @staticmethod
    def _dim_canonical_buckets(dim: int, unique_rows, body_names: set[str]):
        """Merge rows of one parametrize dimension by canonical CLI equivalence."""
        merged: dict[tuple, list] = {}
        covered = 0
        for r_cmds, r_asts, rows in unique_rows.values():
            s_over = {k: set(v) for k, v in r_cmds.items() if k in body_names}
            e_over = {
                k: _canon_cli_ast(v) for k, v in r_asts.items() if k in body_names
            }
            if not s_over and not e_over:
                continue
            key = (
                tuple(sorted((k, tuple(sorted(v))) for k, v in s_over.items())),
                tuple(sorted((k, ast.dump(v)) for k, v in e_over.items())),
            )
            w = len(rows)
            if key in merged:
                merged[key][2] += w
            else:
                merged[key] = [s_over, e_over, w]
            covered += w
        if not merged:
            return []
        buckets = [tuple(item) for item in merged.values()]
        if covered < dim:
            buckets.append(({}, {}, dim - covered))
        return buckets

    @classmethod
    def _active_dim_buckets(cls, dec_dims, body_names: set[str]):
        """Build canonical weighted buckets for parametrize dims touching ``body_names``."""
        active = []
        prod_size = 1
        for dim, unique_rows in dec_dims:
            if buckets := cls._dim_canonical_buckets(dim, unique_rows, body_names):
                active.append((dim, buckets))
                prod_size *= len(buckets)
        return (active, prod_size)

    def _accumulate_param_combos(
        self,
        body: list[ast.stmt],
        base_fix: Mapping[str, set[str]],
        direct: set[str],
        masked: frozenset[str],
        active,
        rest: int,
        cmd_weights: dict[str, int],
    ) -> None:
        """Evaluate joint combinations of stacked parametrize dimensions."""
        for combo in itertools.product(*(b for _, b in active)):
            s_over: dict[str, set[str]] = {}
            e_over: dict[str, ast.AST] = {}
            weight = rest
            for sc, ea, w in combo:
                s_over.update(sc)
                e_over.update(ea)
                weight *= w
            used = self.find_subproc_cmds(
                body, {**base_fix, **s_over}, masked=masked, env_overrides=e_over
            )
            for cmd in used - direct:
                cmd_weights[cmd] = cmd_weights.get(cmd, 0) + weight

    def _subproc_site_names(
        self, body: list[ast.stmt], *, allow_helpers: bool = True
    ) -> tuple[bool, set[str]]:
        """Return ``(has_subproc_site, referenced_names)`` for subprocess/helper paths."""
        sub_mods, sub_dir = set(self.sub_mods), set(self.sub_direct)
        has_site = False
        names: set[str] = set()
        stack: list[list[ast.stmt]] = [body]
        while stack:
            for stmt in stack.pop():
                if isinstance(stmt, (*_FUNC_NODES, ast.ClassDef)):
                    continue
                _record_import(stmt, sub_mods, sub_dir, set())
                for c in _stmt_calls(stmt):
                    f = c.func
                    is_sub = (isinstance(f, ast.Name) and f.id in sub_dir) or (
                        isinstance(f, ast.Attribute)
                        and f.attr in _SUBPROC_CALLS
                        and getattr(f.value, "id", None) in sub_mods
                    )
                    is_hlp = (
                        allow_helpers
                        and isinstance(f, ast.Name)
                        and f.id in self.helpers
                        and self._subproc_site_names(
                            self.helpers[f.id].body, allow_helpers=False
                        )[0]
                    )
                    if is_sub or is_hlp:
                        has_site = True
                        names.update(
                            n.id for n in ast.walk(c) if isinstance(n, ast.Name)
                        )
                _, val = _assign_pair(stmt)
                if val is not None:
                    names.update(n.id for n in ast.walk(val) if isinstance(n, ast.Name))
                stack.extend(_child_stmt_blocks(stmt))
        return (has_site, names)

    def subproc_cmd_weights(
        self,
        body: list[ast.stmt],
        count: int,
        dec_dims,
        *,
        masked: frozenset[str] = frozenset(),
        direct_params: frozenset[str] = frozenset(),
    ) -> tuple[dict[str, int], str | None]:
        """Compute per-command item weights and fail closed above the combo bound."""
        base_fix = {k: v for k, v in self.fix_cmds.items() if k not in direct_params}
        direct = self.find_subproc_cmds(body, base_fix, masked=masked)
        cmd_weights: dict[str, int] = dict.fromkeys(direct, count)
        if not dec_dims:
            return (cmd_weights, None)
        has_site, site_names = self._subproc_site_names(body)
        if not has_site:
            return (cmd_weights, None)
        active, prod_size = self._active_dim_buckets(dec_dims, site_names)
        if not active:
            return (cmd_weights, None)
        if prod_size > _MAX_PARAM_COMBOS:
            return (
                cmd_weights,
                f"exceeds {_MAX_PARAM_COMBOS} canonical CLI parametrize combinations "
                f"({prod_size}); split or simplify stacked parametrize dimensions",
            )
        rest = count // math.prod(dim for dim, _ in active)
        self._accumulate_param_combos(
            body, base_fix, direct, masked, active, rest, cmd_weights
        )
        return (cmd_weights, None)


def scan_file_ast_guards(
    rel_posix: str,
    source: str,
    *,
    tree: ast.Module | None = None,
) -> AstGuardScan:
    """Scan one test file for parametrised-simulation and subprocess ``e2e`` guards."""
    scan = AstGuardScan()
    has_sub_kw = "subprocess" in source
    if "parametrize" not in source and not has_sub_kw:
        return scan
    if tree is None:
        try:
            tree = ast.parse(source)
        except SyntaxError:
            return scan
    mod_markers, _ = _extract_scope_pytestmark(tree.body)
    mod_e2e = "e2e" in mod_markers
    sc = _FileAstScanner(tree)
    for fn, qual, cdecs, ce2e in sc.iter_tests():
        is_param, count, dec_dims, direct_params = sc.parametrize_info([
            *cdecs,
            *fn.decorator_list,
        ])
        nid = f"{rel_posix}::{qual}"
        fn_params = frozenset(sc._param_names(fn))
        if is_param and (n_sim := sc.count_sim_calls(fn.body, masked=fn_params)) > 0:
            scan.parametrised_simulation[nid] = n_sim
        if not has_sub_kw:
            continue
        cmd_weights, limit_err = sc.subproc_cmd_weights(
            fn.body,
            count,
            dec_dims,
            masked=fn_params,
            direct_params=frozenset(direct_params),
        )
        if limit_err is not None:
            scan.scan_errors.append(f"e2e_param_limit: {nid} {limit_err}")
        if not cmd_weights:
            continue
        if mod_e2e or ce2e or sc.has_e2e_decorator(fn.decorator_list):
            for cmd, w in sorted(cmd_weights.items()):
                scan.e2e_command_counts[cmd] = scan.e2e_command_counts.get(cmd, 0) + w
        else:
            scan.unmarked_e2e[nid] = sorted(cmd_weights)
    return scan


def _is_int_map(obj: object) -> bool:
    """Return True if ``obj`` is a ``dict[str, int >= 1]``."""
    return isinstance(obj, dict) and all(
        isinstance(k, str) and isinstance(v, int) and not isinstance(v, bool) and v >= 1
        for k, v in obj.items()
    )


def load_ast_guards_baseline(
    baseline_path: Path, *, repo_root: Path, explicit: bool
) -> tuple[dict[str, object], list[str]]:
    """Load and validate ``test_ast_guards_baseline.json`` with symlink safety."""
    empty: dict[str, object] = {
        "schema_version": AST_BASELINE_SCHEMA_VERSION,
        "parametrised_simulation": {},
        "unmarked_e2e": {},
        "e2e_command_caps": {},
    }
    lbl = baseline_path.as_posix()
    try:
        if not baseline_path.exists() and not _is_link_or_junction(baseline_path):
            return (empty, [f"AST baseline file not found: {lbl}"] if explicit else [])
        res = baseline_path.resolve(strict=True)
        if not explicit and not res.is_relative_to(repo_root):
            return (empty, [f"AST baseline escapes repo root: {lbl}"])
        raw = json.loads(res.read_text(encoding="utf-8"))
    except (OSError, RuntimeError, UnicodeError, json.JSONDecodeError) as exc:
        return (empty, [f"unable to load AST baseline {lbl}: {exc}"])
    if (
        not isinstance(raw, dict)
        or isinstance(raw.get("schema_version"), bool)
        or raw.get("schema_version") != AST_BASELINE_SCHEMA_VERSION
    ):
        return (
            empty,
            [f"{lbl}: expected schema_version {AST_BASELINE_SCHEMA_VERSION}"],
        )
    if extra := sorted(set(raw) - _AST_BASELINE_KEYS):
        return (empty, [f"{lbl}: unknown baseline keys ({', '.join(extra)})"])
    p = raw.get("parametrised_simulation", {})
    u = raw.get("unmarked_e2e", {})
    c = raw.get("e2e_command_caps", {})
    ok_u = isinstance(u, dict) and all(
        isinstance(k, str)
        and isinstance(v, list)
        and v
        and all(isinstance(x, str) and x for x in v)
        for k, v in u.items()
    )
    bad = [
        k
        for ok, k in (
            (_is_int_map(p), "parametrised_simulation"),
            (ok_u, "unmarked_e2e"),
            (_is_int_map(c), "e2e_command_caps"),
        )
        if not ok
    ]
    loaded = (
        {
            **empty,
            "parametrised_simulation": dict(p),
            "unmarked_e2e": {k: sorted(set(v)) for k, v in u.items()},
            "e2e_command_caps": dict(c),
        }
        if not bad
        else empty
    )
    return (loaded, [f"{lbl}: invalid {', '.join(bad)}"] if bad else [])


def _has_link_component(path: Path) -> bool:
    """Return True if ``path`` or any ancestor component is a symlink/junction."""
    cur = path
    while True:
        if _is_link_or_junction(cur):
            return True
        if cur.parent == cur:
            return False
        cur = cur.parent


def write_ast_guards_baseline(
    baseline_path: Path, scan: AstGuardScan, *, repo_root: Path | None = None
) -> None:
    """Write ``scan`` as canonical ASCII-only UTF-8 JSON to ``baseline_path``."""
    if _has_link_component(baseline_path):
        raise ValueError(
            f"AST baseline path is a symlink or junction: {baseline_path.as_posix()}"
        )
    if repo_root is not None and not baseline_path.resolve().is_relative_to(repo_root):
        raise ValueError(
            f"AST baseline path escapes repo root: {baseline_path.as_posix()}"
        )
    payload = {
        "schema_version": AST_BASELINE_SCHEMA_VERSION,
        "parametrised_simulation": dict(sorted(scan.parametrised_simulation.items())),
        "unmarked_e2e": {k: sorted(v) for k, v in sorted(scan.unmarked_e2e.items())},
        "e2e_command_caps": {
            c: n
            for c, n in sorted(scan.e2e_command_counts.items())
            if n > DEFAULT_E2E_COMMAND_CAP
        },
    }
    baseline_path.parent.mkdir(parents=True, exist_ok=True)
    baseline_path.write_text(
        json.dumps(payload, indent=2, ensure_ascii=True) + "\n", encoding="utf-8"
    )


def _ast_split_node_id(node_id: str) -> tuple[str, str | None]:
    """Split an AST baseline node id into ``(normalised_file_path, member)``."""
    if "::" not in node_id:
        path = node_id.replace("\\", "/")
        while path.startswith("./"):
            path = path[2:]
        return path, None
    file_part, member_part = node_id.split("::", 1)
    path = file_part.replace("\\", "/")
    while path.startswith("./"):
        path = path[2:]
    return path, member_part


def _ast_valid_member(member: str | None) -> bool:
    """Return True when ``member`` is ``None`` or a valid AST-guard node member."""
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
    return all(seg and seg == seg.strip() for seg in head.split("::"))


def _ast_test_parts(rel_posix: str) -> tuple[str, ...] | None:
    """Return validated path segments for a relative path under ``test/``."""
    if not rel_posix or rel_posix.startswith(("/", "\\")):
        return None
    if not rel_posix.startswith("test/"):
        return None
    parts = tuple(rel_posix.split("/"))
    if any(not part or part in {".", ".."} for part in parts):
        return None
    return parts


def _ast_layout_kind(parts: tuple[str, ...]) -> str:
    """Classify a validated ``test/`` path as legacy_only, wave3_only, shared, or other."""
    if len(parts) == 2:
        return "legacy_only" if parts[1].endswith(".py") else "other"
    subdir = parts[1]
    if subdir in _LEGACY_ONLY_SUBDIRS:
        return "legacy_only"
    if subdir in _WAVE3_ONLY_SUBDIRS:
        return "wave3_only"
    if subdir in _SHARED_TEST_SUBDIRS:
        return "shared"
    return "other"


def _ast_infer_layout(nodes: Iterable[str]) -> str | None:
    """Infer ``"legacy"`` or ``"wave3"`` layout from disjoint node IDs."""
    has_legacy = False
    has_wave3 = False
    for node in nodes:
        file_part, _ = _ast_split_node_id(node)
        parts = _ast_test_parts(file_part)
        if parts is None:
            continue
        kind = _ast_layout_kind(parts)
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


def _ast_cross_layout_pair(
    path_a: str,
    path_b: str,
    *,
    source_layout: str | None,
    target_layout: str | None,
) -> bool:
    """Return True when two paths form a valid legacy <-> Wave 3 relocation."""
    parts_a = _ast_test_parts(path_a)
    parts_b = _ast_test_parts(path_b)
    if parts_a is None or parts_b is None or parts_a == parts_b:
        return False
    if parts_a[-1] != parts_b[-1]:
        return False
    sub_a = parts_a[1] if len(parts_a) >= 3 else ""
    sub_b = parts_b[1] if len(parts_b) >= 3 else ""
    if sub_a == sub_b:
        return False
    kind_a = _ast_layout_kind(parts_a)
    kind_b = _ast_layout_kind(parts_b)
    if "other" in (kind_a, kind_b) or kind_a == kind_b:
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
    if source_layout == "wave3" and target_layout == "legacy":
        return kind_a in {"wave3_only", "shared"} and kind_b in {
            "legacy_only",
            "shared",
        }
    return False


def _ast_pair_remaining(
    unmatched_sources: Sequence[str],
    remaining_targets: Sequence[str],
    *,
    source_layout: str | None,
    target_layout: str | None,
) -> dict[str, str]:
    """Pair remaining unmatched AST node IDs strictly 1-to-1 across layouts."""
    targets_by_key: dict[tuple[str, str | None], list[tuple[str, str]]] = defaultdict(
        list
    )
    for tgt in remaining_targets:
        tgt_file, tgt_member = _ast_split_node_id(tgt)
        if not _ast_valid_member(tgt_member):
            continue
        tgt_parts = _ast_test_parts(tgt_file)
        if tgt_parts is None:
            continue
        targets_by_key[tgt_parts[-1], tgt_member].append((tgt, tgt_file))

    src_candidates: dict[str, list[str]] = {}
    tgt_candidates: dict[str, list[str]] = defaultdict(list)
    for src in unmatched_sources:
        src_file, src_member = _ast_split_node_id(src)
        if not _ast_valid_member(src_member):
            continue
        src_parts = _ast_test_parts(src_file)
        if src_parts is None:
            continue
        matches = [
            tgt
            for tgt, tgt_file in targets_by_key.get((src_parts[-1], src_member), ())
            if _ast_cross_layout_pair(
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


def _ast_cross_layout_map(
    source_nodes: Iterable[str],
    target_nodes: Iterable[str],
    *,
    source_layout: str | None = None,
    target_layout: str | None = None,
) -> dict[str, str]:
    """Map observed AST-guard node IDs onto baseline node IDs exact-first."""
    sources = list(dict.fromkeys(source_nodes))
    targets = list(dict.fromkeys(target_nodes))
    target_set = set(targets)
    mapping: dict[str, str] = {}
    used_targets: set[str] = set()
    unmatched: list[str] = []
    for src in sources:
        if src in target_set:
            mapping[src] = src
            used_targets.add(src)
        else:
            unmatched.append(src)
    remaining = [tgt for tgt in targets if tgt not in used_targets]
    if unmatched and remaining:
        eff_src = (
            source_layout if source_layout is not None else _ast_infer_layout(sources)
        )
        eff_tgt = (
            target_layout if target_layout is not None else _ast_infer_layout(targets)
        )
        mapping.update(
            _ast_pair_remaining(
                unmatched,
                remaining,
                source_layout=eff_src,
                target_layout=eff_tgt,
            )
        )
    return mapping


def compare_ast_guards_against_baseline(
    scan: AstGuardScan,
    baseline: Mapping[str, object],
    *,
    default_e2e_cap: int = DEFAULT_E2E_COMMAND_CAP,
    scan_layout: str | None = None,
) -> list[str]:
    """Enforce monotonic AST-guard ratchet: fail on new debt AND stale entries."""
    errs: list[str] = list(scan.scan_errors)
    b_sim = baseline["parametrised_simulation"]
    b_unm = baseline["unmarked_e2e"]
    b_caps = baseline["e2e_command_caps"]
    assert (
        isinstance(b_sim, dict) and isinstance(b_unm, dict) and isinstance(b_caps, dict)
    )
    hint = "; run --update-ast-baseline"
    eff_scan_layout = (
        scan_layout
        if scan_layout is not None
        else _ast_infer_layout(
            [*scan.parametrised_simulation.keys(), *scan.unmarked_e2e.keys()]
        )
    )
    eff_base_layout = _ast_infer_layout([*b_sim.keys(), *b_unm.keys()])

    sim_map = _ast_cross_layout_map(
        scan.parametrised_simulation.keys(),
        b_sim.keys(),
        source_layout=eff_scan_layout,
        target_layout=eff_base_layout,
    )
    matched_b_sim = set(sim_map.values())
    for nid in sorted(scan.parametrised_simulation):
        obs = scan.parametrised_simulation[nid]
        base_nid = sim_map.get(nid)
        if base_nid is None:
            errs.append(f"parametrised_simulation: NEW {nid} ({obs} call(s))")
            continue
        base = b_sim[base_nid]
        if obs > base:
            errs.append(f"parametrised_simulation: INCREASED {nid} ({base} -> {obs})")
        elif obs < base:
            errs.append(f"parametrised_simulation: STALE {nid} ({base} -> {obs}){hint}")
    for base_nid in sorted(b_sim):
        if base_nid not in matched_b_sim:
            errs.append(
                f"parametrised_simulation: STALE {base_nid} ({b_sim[base_nid]} -> 0){hint}"
            )

    unm_map = _ast_cross_layout_map(
        scan.unmarked_e2e.keys(),
        b_unm.keys(),
        source_layout=eff_scan_layout,
        target_layout=eff_base_layout,
    )
    matched_b_unm = set(unm_map.values())
    for nid in sorted(scan.unmarked_e2e):
        obs_c = set(scan.unmarked_e2e[nid])
        base_nid = unm_map.get(nid)
        base_c = set(b_unm[base_nid]) if base_nid is not None else set()
        if extra := sorted(obs_c - base_c):
            errs.append(
                f"unmarked_e2e: NEW {nid} ({', '.join(extra)}); add @pytest.mark.e2e"
            )
        if stale := sorted(base_c - obs_c):
            errs.append(f"unmarked_e2e: STALE {nid} ({', '.join(stale)}){hint}")
    for base_nid in sorted(b_unm):
        if base_nid not in matched_b_unm:
            stale_cmds = ", ".join(sorted(set(b_unm[base_nid])))
            errs.append(f"unmarked_e2e: STALE {base_nid} ({stale_cmds}){hint}")

    for cmd in sorted(set(scan.e2e_command_counts) | set(b_caps)):
        obs, bcap = scan.e2e_command_counts.get(cmd, 0), b_caps.get(cmd)
        cap = bcap if bcap is not None else default_e2e_cap
        if obs > cap:
            errs.append(f"e2e_command_cap: `{cmd}` has {obs} e2e items (cap {cap})")
        elif bcap is not None and (bcap <= default_e2e_cap or obs < bcap):
            errs.append(f"e2e_command_cap: STALE `{cmd}` ({bcap} vs {obs}){hint}")
    return errs


def _check_bijection_violation(
    rel_posix: str,
    tree: ast.Module | None,
    *,
    is_auto: bool,
) -> str | None:
    """Return any Wave 3 axis-directory bijection violation for one file."""
    if is_auto:
        return check_wave3_directory_bijection(rel_posix, "native", is_e2e=False)
    if tree is None:
        return None
    mod_markers, _ = _extract_scope_pytestmark(tree.body)
    primary_axes = mod_markers & AXIS_MARKERS
    if len(primary_axes) != 1:
        return None
    return check_wave3_directory_bijection(
        rel_posix,
        next(iter(primary_axes)),
        is_e2e=("e2e" in mod_markers),
    )


def _check_axis_markers(
    repo_root: Path,
    test_files: list[Path],
    *,
    enforce_wave3_bijection: bool = False,
) -> tuple[int, int, list[str], list[str], AstGuardScan]:
    """Scan test files for single-axis markers and syntactic AST guards in one pass."""
    violations: list[str] = []
    read_errors: list[str] = []
    ast_scan = AstGuardScan()
    checked = auto_applied = 0
    for path in test_files:
        rel = path.relative_to(repo_root)
        rel_posix = rel.as_posix()
        try:
            target = path.resolve(strict=True)
        except (OSError, RuntimeError) as exc:
            read_errors.append(f"{rel_posix}: {exc}")
            continue
        if not target.is_relative_to(repo_root):
            read_errors.append(f"{rel_posix}: resolved path escapes repo root")
            continue
        try:
            source = path.read_text(encoding="utf-8")
        except (OSError, UnicodeError) as exc:
            read_errors.append(f"{rel_posix}: {exc}")
            continue
        is_auto = is_auto_applied(rel)
        if is_auto:
            auto_applied += 1
        else:
            checked += 1
        try:
            tree: ast.Module | None = ast.parse(source)
        except SyntaxError:
            tree = None
        err = check_file_axis_markers(
            rel_posix, source, auto_applied=is_auto, tree=tree
        )
        if err is not None:
            violations.append(err)
        elif enforce_wave3_bijection:
            bijection_err = _check_bijection_violation(rel_posix, tree, is_auto=is_auto)
            if bijection_err is not None:
                violations.append(bijection_err)
        if tree is not None:
            part = scan_file_ast_guards(rel_posix, source, tree=tree)
            ast_scan.parametrised_simulation.update(part.parametrised_simulation)
            ast_scan.unmarked_e2e.update(part.unmarked_e2e)
            ast_scan.scan_errors.extend(part.scan_errors)
            for cmd, cnt in part.e2e_command_counts.items():
                ast_scan.e2e_command_counts[cmd] = (
                    ast_scan.e2e_command_counts.get(cmd, 0) + cnt
                )
    return (checked, auto_applied, violations, read_errors, ast_scan)


def _eval_ast_baseline(
    ast_scan: AstGuardScan,
    repo_root: Path,
    baseline_arg: str | None,
    update: bool,
    *,
    scan_layout: str | None = None,
) -> tuple[Path, list[str]]:
    """Resolve baseline path and evaluate ``ast_scan`` unless updating."""
    explicit = baseline_arg is not None
    path = Path(baseline_arg) if explicit else repo_root / DEFAULT_AST_BASELINE_REL
    if update:
        return (path, list(ast_scan.scan_errors))
    baseline, errs = load_ast_guards_baseline(
        path, repo_root=repo_root, explicit=explicit
    )
    return (
        path,
        errs
        or compare_ast_guards_against_baseline(
            ast_scan, baseline, scan_layout=scan_layout
        ),
    )


class _AsciiArgumentParser(argparse.ArgumentParser):
    """ArgumentParser whose CLI usage diagnostics are always ASCII-safe."""

    def error(self, message: str) -> NoReturn:
        self.print_usage(sys.stderr)
        self.exit(2, _to_ascii(f"{self.prog}: error: {message}\n"))


def _parse_args(argv: list[str]) -> argparse.Namespace:
    """Parse CLI arguments for ``check_test_markers.py``."""
    p = _AsciiArgumentParser(
        prog=_to_ascii(Path(argv[0]).name) if argv else "check_test_markers.py"
    )
    p.add_argument("repo_root", nargs="?", default=None)
    p.add_argument("--ast-baseline", default=None)
    p.add_argument("--update-ast-baseline", action="store_true")
    return p.parse_args(argv[1:])


def main(argv: list[str]) -> int:
    """Run marker-axis, lane-coverage, and syntactic AST guard checks on a repository."""
    args = _parse_args(argv)

    repo_root = (
        Path(args.repo_root).resolve() if args.repo_root else Path.cwd().resolve()
    )
    test_root = repo_root / "test"
    if _is_link_or_junction(test_root):
        print(
            _to_ascii(
                "[X] gh#2349 lane-coverage lint: "
                "unsupported directory symlink or junction: test"
            ),
            file=sys.stderr,
        )
        return 1
    if not test_root.is_dir():
        print(_to_ascii(f"[X] test/ not found under {repo_root}"), file=sys.stderr)
        return 1

    test_layout = _detect_test_tree_layout(test_root)
    test_files, lane_errors, orphans = _check_lane_coverage(
        repo_root, test_root=test_root
    )
    checked, auto_applied, violations, read_errors, ast_scan = _check_axis_markers(
        repo_root,
        test_files,
        enforce_wave3_bijection=(test_layout == "wave3"),
    )
    baseline_path, ast_errors = _eval_ast_baseline(
        ast_scan,
        repo_root,
        args.ast_baseline,
        args.update_ast_baseline,
        scan_layout=test_layout,
    )

    failed = False
    if read_errors:
        failed = True
        print(
            "[X] gh#2349 marker lint: unable to read test files as UTF-8:",
            file=sys.stderr,
        )
        for err in read_errors:
            print(_to_ascii(f"  - {err}"), file=sys.stderr)

    if violations:
        failed = True
        print(
            "[X] gh#2349 marker lint: test files violating the single primary-axis contract:",
            file=sys.stderr,
        )
        for err in violations:
            print(_to_ascii(f"  - {err}"), file=sys.stderr)
        print(
            "Declare exactly one primary axis at module level "
            "(`pytestmark = pytest.mark.<tooling|unit|native|physics>`), "
            "or auto-apply via a conftest.py hook.",
            file=sys.stderr,
        )

    if lane_errors:
        failed = True
        print(
            "[X] gh#2349 lane-coverage lint: invalid Makefile TEST_DEFAULT_PATHS "
            "or test-tree layout:",
            file=sys.stderr,
        )
        for err in lane_errors:
            print(_to_ascii(f"  - {err}"), file=sys.stderr)

    if orphans:
        failed = True
        print(
            "[X] gh#2349 lane-coverage lint: orphan test files outside "
            "Makefile TEST_DEFAULT_PATHS and peripheral surfaces:",
            file=sys.stderr,
        )
        for rel_str in orphans:
            print(_to_ascii(f"  - {rel_str}"), file=sys.stderr)
        print(
            "Move each file into a directory listed in Makefile "
            "TEST_DEFAULT_PATHS or a documented peripheral surface "
            f"({', '.join(PERIPHERAL_TEST_DIRS)}), or register the lane "
            "explicitly.",
            file=sys.stderr,
        )

    if ast_errors:
        failed = True
        print(
            "[X] gh#2349 AST guard lint: violations or baseline drift detected:",
            file=sys.stderr,
        )
        for err in ast_errors:
            print(_to_ascii(f"  - {err}"), file=sys.stderr)

    if failed:
        return 1

    if args.update_ast_baseline:
        try:
            write_ast_guards_baseline(
                baseline_path,
                ast_scan,
                repo_root=None if args.ast_baseline is not None else repo_root,
            )
        except (OSError, ValueError) as exc:
            print(_to_ascii(f"[X] gh#2349 AST guard lint: {exc}"), file=sys.stderr)
            return 1
        print(
            _to_ascii(
                f"[OK] Updated AST guards baseline at {baseline_path.as_posix()} "
                f"({len(ast_scan.parametrised_simulation)} parametrised_simulation, "
                f"{len(ast_scan.unmarked_e2e)} unmarked_e2e)."
            )
        )
        return 0

    print(
        f"[OK] {checked} test files satisfy the single-axis marker contract; "
        f"{auto_applied} files pick up a marker via conftest auto-apply; "
        f"all {len(test_files)} test files are covered by Makefile "
        "TEST_DEFAULT_PATHS or peripheral surfaces; "
        f"AST guards OK ({len(ast_scan.parametrised_simulation)} baselined "
        f"parametrised_simulation, {len(ast_scan.unmarked_e2e)} baselined unmarked_e2e)."
    )
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv))
