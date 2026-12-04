#!/usr/bin/env python3
"""Inventory recorded test debt without importing or executing repository code.

Selectors in test/known_defects.yml use exact attributes or an id_prefix (not
regular expressions). Each stored record must match exactly once. Counts are
records, not unique bugs or passing tests; weighted occurrences and mutation
slices are separate quantities. Active and rationale issue existence/state is
checked by CI, offline checks validate syntax only. Report mode returns zero
even with findings.
"""

import argparse
import ast
from collections import Counter
from dataclasses import dataclass, replace
import json
import os
from pathlib import Path
import re
import stat
from typing import NamedTuple

import yaml

LINKS = "test/known_defects.yml"
SCHEMA = "test/unit/schema_contract_baseline.json"
MUTATIONS = "test/unit/known_mutation_gaps.json"
LEGACY_TABLE_ROUNDTRIP = "test/unit/test_legacy_table_roundtrip.py"
JACOBIAN = "src/suews_bridge/tests/yaml_jacobian.rs"
OBSERVER = "scripts/suews/gen_capi_field_observer.py"
MANIFEST = "src/suews_bridge/test_observer/observer_manifest.rs"
OPTION_SWEEP = "test/physics/test_option_sweep.py"
ACTIVE_CLASSES = ("defect", "coverage_gap")
RATIONALE_CLASSES = ("accepted_exception",)
CLASSES = (*ACTIVE_CLASSES, *RATIONALE_CLASSES)
STRING = r'"(?:[^"\\]|\\.)*"'
_SAFE_SCALAR_BUILTINS = frozenset({
    "all",
    "any",
    "bool",
    "hash",
    "id",
    "isinstance",
    "len",
    "print",
    "repr",
    "str",
})
_SAFE_ELEMENT_BUILTINS = frozenset({
    "dict",
    "enumerate",
    "frozenset",
    "iter",
    "list",
    "max",
    "min",
    "next",
    "reversed",
    "set",
    "sorted",
    "sum",
    "tuple",
    "zip",
})
_SAFE_SCALAR_METHODS = frozenset({
    "count",
    "index",
    "isdisjoint",
    "issubset",
    "issuperset",
})
_SAFE_ELEMENT_METHODS = frozenset({
    "copy",
    "difference",
    "get",
    "intersection",
    "items",
    "symmetric_difference",
    "union",
    "values",
})
_DYNAMIC_EXEC_BUILTINS = frozenset({"eval", "exec"})
_DYNAMIC_NAMESPACE_BUILTINS = frozenset({"globals", "locals", "vars"})


class _Taint(NamedTuple):
    root: str
    iter_mutable: bool
    value_mutable: bool


def _unique_pairs(pairs):
    result = {}
    for key, value in pairs:
        if key in result:
            raise ValueError(f"duplicate key: {key!r}")
        result[key] = value
    return result


class UniqueLoader(yaml.SafeLoader):
    """Reject duplicate YAML keys instead of silently discarding mappings."""


def _yaml_mapping(loader, node):
    return _unique_pairs(
        (loader.construct_object(key), loader.construct_object(value))
        for key, value in node.value
    )


UniqueLoader.add_constructor(
    yaml.resolver.BaseResolver.DEFAULT_MAPPING_TAG, _yaml_mapping
)


def _is_link_or_junction(path: Path) -> bool:
    """Return True when ``path`` is a symlink or a Windows directory junction."""
    return path.is_symlink() or (hasattr(path, "is_junction") and path.is_junction())


def _safe_repo_file(root: Path, name: str) -> Path:
    """Resolve ``root / name`` while rejecting traversal and symlink/junction components."""
    if not name or "\\" in name or name.startswith("/"):
        raise ValueError(f"unsafe relative path: {name!r}")
    parts = Path(name).parts
    if any(part in {"", ".", ".."} for part in parts):
        raise ValueError(f"unsafe relative path: {name!r}")
    resolved_root = root.resolve()
    current = resolved_root
    for idx, part in enumerate(parts):
        current = current / part
        try:
            st = os.lstat(current)
        except OSError as exc:
            if isinstance(exc, FileNotFoundError):
                raise
            raise ValueError(f"cannot inspect {name!r}: {exc}") from exc
        if stat.S_ISLNK(st.st_mode) or _is_link_or_junction(current):
            rel_bad = "/".join(parts[: idx + 1])
            raise ValueError(
                f"symlink or junction component not permitted: {rel_bad!r}"
            )
    resolved_target = current.resolve(strict=True)
    if not resolved_target.is_relative_to(resolved_root):
        raise ValueError(f"path escapes repository root: {name!r}")
    return current


def _load(root, name):
    source = _safe_repo_file(root, name).read_text(encoding="utf-8")
    if name.endswith(".json"):
        payload = json.loads(source, object_pairs_hook=_unique_pairs)
    else:
        payload = yaml.load(source, Loader=UniqueLoader)
    return _container(payload, dict, name, "<root>")


def _container(value, expected, name, key):
    if not isinstance(value, expected):
        kind = "mapping" if expected is dict else "list"
        raise ValueError(f"{name}: {key} must be a {kind}")
    return value


def _entries(payload, name):
    entries = _container(payload["entries"], list, name, "entries")
    for index, item in enumerate(entries):
        _container(item, dict, name, f"entries/{index}")
    return entries


def _issue(value):
    if type(value) is int and value > 0:
        return value
    if isinstance(value, str) and re.fullmatch(r"#[1-9][0-9]*", value):
        return int(value[1:])
    raise ValueError(f"malformed issue reference: {value!r}")


def _record(ledger, identifier, source, **attributes):
    return {"ledger": ledger, "id": identifier, "source": source, **attributes}


def _python_values(root, name, names):
    """Read named module constants using literals, names and set union only."""
    tree = ast.parse(_safe_repo_file(root, name).read_text(encoding="utf-8"), filename=name)
    definitions = {}
    repeated = set()
    initial_targets = set()
    for node in tree.body:
        if isinstance(node, (ast.Assign, ast.AnnAssign)):
            targets = node.targets if isinstance(node, ast.Assign) else [node.target]
            for target in targets:
                if isinstance(target, ast.Name):
                    if target.id in definitions:
                        repeated.add(target.id)
                    definitions[target.id] = node.value
                    initial_targets.add(target)

    dependencies = set(names)
    dep_values = {}

    def evaluate(node, stack=()):
        if isinstance(node, ast.Name):
            dependencies.add(node.id)
            if node.id in repeated:
                raise ValueError(f"{name}: repeated constant {node.id}")
            if node.id in stack:
                raise ValueError(f"{name}: cyclic constant {node.id}")
            value = evaluate(definitions[node.id], (*stack, node.id))
            dep_values[node.id] = value
            return value
        if isinstance(node, ast.BinOp) and isinstance(node.op, ast.BitOr):
            return evaluate(node.left, stack) | evaluate(node.right, stack)
        if isinstance(node, ast.Dict):
            return _unique_pairs(
                (evaluate(key, stack), evaluate(value, stack))
                for key, value in zip(node.keys, node.values, strict=True)
            )
        if isinstance(node, (ast.List, ast.Tuple, ast.Set)):
            values = [evaluate(item, stack) for item in node.elts]
            if isinstance(node, ast.Set):
                if len(set(values)) != len(values):
                    raise ValueError(f"{name}: duplicate set entry")
                return set(values)
            return tuple(values) if isinstance(node, ast.Tuple) else values
        return ast.literal_eval(node)

    values = {key: evaluate(ast.Name(id=key)) for key in names}
    _reject_constant_mutations(tree, name, dependencies, dep_values, initial_targets)
    return values


def _is_mutable(value) -> bool:
    return isinstance(value, (dict, list, set))


def _has_mutable_elements(value) -> bool:
    if isinstance(value, dict):
        return any(
            _is_mutable(item) or _has_mutable_elements(item)
            for item in (*value.keys(), *value.values())
        )
    if isinstance(value, (list, tuple, set)):
        return any(_is_mutable(item) or _has_mutable_elements(item) for item in value)
    return False


def _deep_taint(name: str) -> _Taint:
    return _Taint(name, True, True)


def _dict_taint(name: str) -> _Taint:
    return _Taint(name, False, True)


def _root_taint(name: str, value: object) -> _Taint | None:
    has_mutable = _has_mutable_elements(value)
    if not (_is_mutable(value) or has_mutable):
        return None
    if isinstance(value, dict):
        return _Taint(name, False, has_mutable)
    return _Taint(name, has_mutable, has_mutable)


def _merge_taint(first: _Taint | None, second: _Taint | None) -> _Taint | None:
    if first is None:
        return second
    if second is None:
        return first
    return _Taint(
        first.root,
        first.iter_mutable or second.iter_mutable,
        first.value_mutable or second.value_mutable,
    )


def _collect_target_names(node: ast.AST, out: set[str]) -> None:
    if isinstance(node, ast.Name):
        out.add(node.id)
    elif isinstance(node, (ast.Tuple, ast.List)):
        for elt in node.elts:
            _collect_target_names(elt, out)
    elif isinstance(node, ast.Starred):
        _collect_target_names(node.value, out)


def _collect_pattern_names(pattern: ast.pattern, out: set[str]) -> None:
    if isinstance(pattern, ast.MatchAs):
        if pattern.name:
            out.add(pattern.name)
        if pattern.pattern is not None:
            _collect_pattern_names(pattern.pattern, out)
    elif isinstance(pattern, ast.MatchStar):
        if pattern.name:
            out.add(pattern.name)
    elif isinstance(pattern, ast.MatchMapping):
        if pattern.rest:
            out.add(pattern.rest)
        for sub in pattern.patterns:
            _collect_pattern_names(sub, out)
    elif isinstance(pattern, (ast.MatchSequence, ast.MatchOr)):
        for sub in pattern.patterns:
            _collect_pattern_names(sub, out)
    elif isinstance(pattern, ast.MatchClass):
        for sub in (*pattern.patterns, *pattern.kwd_patterns):
            _collect_pattern_names(sub, out)


def _walk_named_exprs(expr: ast.AST, record) -> None:
    if isinstance(expr, ast.Lambda):
        for default in (*expr.args.defaults, *expr.args.kw_defaults):
            if default is not None:
                _walk_named_exprs(default, record)
        return
    if isinstance(expr, ast.NamedExpr):
        record(expr.target.id)
    for child in ast.iter_child_nodes(expr):
        _walk_named_exprs(child, record)


def _walk_target_exprs(target: ast.AST, record) -> None:
    if isinstance(target, ast.Subscript):
        _walk_named_exprs(target.value, record)
        _walk_named_exprs(target.slice, record)
    elif isinstance(target, ast.Attribute):
        _walk_named_exprs(target.value, record)
    elif isinstance(target, (ast.Tuple, ast.List)):
        for elt in target.elts:
            _walk_target_exprs(elt, record)
    elif isinstance(target, ast.Starred):
        _walk_target_exprs(target.value, record)


def _record_target_bindings(target: ast.AST, record) -> None:
    names: set[str] = set()
    _collect_target_names(target, names)
    for name in names:
        record(name)
    _walk_target_exprs(target, record)


def _walk_compound_bindings(stmt: ast.stmt, record, walk_block) -> None:
    if isinstance(stmt, (ast.For, ast.AsyncFor)):
        _record_target_bindings(stmt.target, record)
        _walk_named_exprs(stmt.iter, record)
        walk_block(stmt.body, False)
        walk_block(stmt.orelse, False)
    elif isinstance(stmt, (ast.With, ast.AsyncWith)):
        for item in stmt.items:
            _walk_named_exprs(item.context_expr, record)
            if item.optional_vars is not None:
                _record_target_bindings(item.optional_vars, record)
        walk_block(stmt.body, False)
    elif isinstance(stmt, (ast.If, ast.While)):
        _walk_named_exprs(stmt.test, record)
        walk_block(stmt.body, False)
        walk_block(stmt.orelse, False)
    elif isinstance(stmt, (ast.Try, ast.TryStar)):
        walk_block(stmt.body, False)
        for handler in stmt.handlers:
            if handler.type is not None:
                _walk_named_exprs(handler.type, record)
            if handler.name:
                record(handler.name)
            walk_block(handler.body, False)
        walk_block(stmt.orelse, False)
        walk_block(stmt.finalbody, False)
    elif isinstance(stmt, ast.Match):
        _walk_named_exprs(stmt.subject, record)
        for case in stmt.cases:
            names: set[str] = set()
            _collect_pattern_names(case.pattern, names)
            for name in names:
                record(name)
            if case.guard is not None:
                _walk_named_exprs(case.guard, record)
            walk_block(case.body, False)
    else:
        _walk_named_exprs(stmt, record)


def _record_ann_aug_bindings(stmt: ast.AnnAssign | ast.AugAssign, record) -> None:
    if isinstance(stmt.target, ast.Name):
        record(stmt.target.id)
    else:
        _walk_target_exprs(stmt.target, record)
    if isinstance(stmt, ast.AnnAssign):
        _walk_named_exprs(stmt.annotation, record)
    if stmt.value is not None:
        _walk_named_exprs(stmt.value, record)


def _record_def_header_named_exprs(
    stmt: ast.FunctionDef | ast.AsyncFunctionDef | ast.ClassDef, record
) -> None:
    for dec in stmt.decorator_list:
        _walk_named_exprs(dec, record)
    if isinstance(stmt, ast.ClassDef):
        for base in stmt.bases:
            _walk_named_exprs(base, record)
        for kw in stmt.keywords:
            _walk_named_exprs(kw.value, record)
        return
    for default in (*stmt.args.defaults, *stmt.args.kw_defaults):
        if default is not None:
            _walk_named_exprs(default, record)
    for arg in (
        *stmt.args.posonlyargs,
        *stmt.args.args,
        *stmt.args.kwonlyargs,
        *(a for a in (stmt.args.vararg, stmt.args.kwarg) if a is not None),
    ):
        if arg.annotation is not None:
            _walk_named_exprs(arg.annotation, record)
    if stmt.returns is not None:
        _walk_named_exprs(stmt.returns, record)


def _collect_scope_bindings(
    stmts: list[ast.stmt],
) -> tuple[set[str], dict[str, ast.FunctionDef], set[str], set[str]]:
    """Collect names bound directly in a scope, plus uniquely defined local functions."""
    bound: set[str] = set()
    global_names: set[str] = set()
    nonlocal_names: set[str] = set()
    candidates: dict[str, ast.FunctionDef] = {}
    bind_counts: Counter[str] = Counter()

    def record(name: str) -> None:
        bound.add(name)
        bind_counts[name] += 1

    def walk_block(block: list[ast.stmt], top_level: bool) -> None:
        for stmt in block:
            if isinstance(stmt, ast.FunctionDef):
                record(stmt.name)
                _record_def_header_named_exprs(stmt, record)
                if top_level and not stmt.decorator_list:
                    candidates[stmt.name] = stmt
            elif isinstance(stmt, (ast.AsyncFunctionDef, ast.ClassDef)):
                record(stmt.name)
                _record_def_header_named_exprs(stmt, record)
            elif isinstance(stmt, ast.Assign):
                for target in stmt.targets:
                    _record_target_bindings(target, record)
                _walk_named_exprs(stmt.value, record)
            elif isinstance(stmt, (ast.AnnAssign, ast.AugAssign)):
                _record_ann_aug_bindings(stmt, record)
            elif isinstance(stmt, (ast.Import, ast.ImportFrom)):
                for alias in stmt.names:
                    if alias.name != "*":
                        record(alias.asname or alias.name.split(".", 1)[0])
            elif isinstance(stmt, ast.Global):
                global_names.update(stmt.names)
            elif isinstance(stmt, ast.Nonlocal):
                nonlocal_names.update(stmt.names)
            else:
                _walk_compound_bindings(stmt, record, walk_block)

    walk_block(stmts, True)
    unique_funcs = {
        name: fn for name, fn in candidates.items() if bind_counts[name] == 1
    }
    return bound, unique_funcs, global_names, nonlocal_names


def _function_param_names(args: ast.arguments) -> set[str]:
    names = {arg.arg for arg in (*args.posonlyargs, *args.args, *args.kwonlyargs)}
    if args.vararg is not None:
        names.add(args.vararg.arg)
    if args.kwarg is not None:
        names.add(args.kwarg.arg)
    return names


def _collect_rebound_outer_names(stmts: list[ast.stmt]) -> tuple[set[str], set[str]]:
    """Collect global and nonlocal names bound inside nested scopes."""
    rebound_globals: set[str] = set()
    rebound_nonlocals: set[str] = set()

    def walk(block: list[ast.stmt]) -> None:
        for stmt in block:
            if isinstance(stmt, (ast.FunctionDef, ast.AsyncFunctionDef, ast.ClassDef)):
                sub_bound, _, sub_globals, sub_nonlocals = _collect_scope_bindings(
                    stmt.body
                )
                rebound_globals.update(sub_bound & sub_globals)
                rebound_nonlocals.update(sub_bound & sub_nonlocals)
                walk(stmt.body)
            else:
                for sub_attr in ("body", "orelse", "finalbody"):
                    sub = getattr(stmt, sub_attr, None)
                    if isinstance(sub, list):
                        walk(sub)
                if isinstance(stmt, (ast.Try, ast.TryStar)):
                    for handler in stmt.handlers:
                        walk(handler.body)
                elif isinstance(stmt, ast.Match):
                    for case in stmt.cases:
                        walk(case.body)

    walk(stmts)
    return rebound_globals, rebound_nonlocals


def _bind_pos_taints(
    args: ast.arguments,
    pos_taints: list[tuple[bool, _Taint | None]],
    add,
) -> None:
    positional = [*args.posonlyargs, *args.args]
    seen_star = False
    for index, (is_starred, taint) in enumerate(pos_taints):
        if is_starred:
            seen_star = True
        if taint is None:
            continue
        if is_starred:
            if taint.iter_mutable:
                deep = _deep_taint(taint.root)
                for param in positional:
                    add(param.arg, deep)
                if args.vararg is not None:
                    add(args.vararg.arg, deep)
        elif seen_star:
            for param in positional:
                add(param.arg, taint)
            if args.vararg is not None:
                add(args.vararg.arg, _deep_taint(taint.root))
        elif index < len(positional):
            add(positional[index].arg, taint)
        elif args.vararg is not None:
            add(args.vararg.arg, _deep_taint(taint.root))


def _bind_call_taints(
    func_def: ast.FunctionDef,
    call: ast.Call,
    pos_taints: list[tuple[bool, _Taint | None]],
    kw_taints: list[tuple[str | None, _Taint | None]],
) -> dict[str, _Taint]:
    """Map tracked call arguments onto the callee's parameter names."""
    args = func_def.args
    kw_by_name = {arg.arg: arg.arg for arg in (*args.args, *args.kwonlyargs)}
    bound: dict[str, _Taint] = {}

    def add(param: str, taint: _Taint) -> None:
        bound[param] = _merge_taint(bound.get(param), taint)  # type: ignore[assignment]

    _bind_pos_taints(args, pos_taints, add)
    for key, taint in kw_taints:
        if taint is None:
            continue
        if key is None:
            if taint.value_mutable:
                deep = _deep_taint(taint.root)
                for param_name in kw_by_name.values():
                    add(param_name, deep)
                if args.kwarg is not None:
                    add(args.kwarg.arg, _dict_taint(taint.root))
        elif key in kw_by_name:
            add(key, taint)
        elif args.kwarg is not None:
            add(args.kwarg.arg, _dict_taint(taint.root))
    return bound


def _has_future_annotations(tree: ast.Module) -> bool:
    stmts = tree.body
    index = 0
    if (
        stmts
        and isinstance(stmts[0], ast.Expr)
        and isinstance(stmts[0].value, ast.Constant)
        and isinstance(stmts[0].value.value, str)
    ):
        index = 1
    while index < len(stmts):
        stmt = stmts[index]
        if (
            isinstance(stmt, ast.ImportFrom)
            and stmt.level == 0
            and stmt.module == "__future__"
        ):
            if any(alias.name == "annotations" for alias in stmt.names):
                return True
            index += 1
            continue
        break
    return False


@dataclass(frozen=True)
class _ScopeCtx:
    local_funcs: dict[str, ast.FunctionDef]
    local_bound: set[str]
    enclosing_funcs: dict[
        str, tuple[ast.FunctionDef, dict[str, _Taint], set[str], dict, dict]
    ]
    enclosing_bound: set[str]
    global_names: set[str]
    nonlocal_names: set[str]
    enclosing_env: dict[str, _Taint] | None
    scope_kind: str
    nonlocal_owners: dict[str, dict[str, _Taint]]
    walrus_env: dict[str, _Taint] | None = None


class _ConstantMutationChecker:
    """Reject mutations, mutating aliases, and unsupported escapes of ledger constants."""

    def __init__(
        self,
        tree: ast.Module,
        name: str,
        dependencies: set[str],
        dep_values: dict[str, object],
        initial_targets: set[ast.Name],
    ) -> None:
        self.tree = tree
        self.name = name
        self.dependencies = dependencies
        self.initial_targets = initial_targets
        self.postponed_annotations = _has_future_annotations(tree)
        self.root_taints: dict[str, _Taint] = {
            dep: taint
            for dep, value in dep_values.items()
            if (taint := _root_taint(dep, value)) is not None
        }
        self.module_env: dict[str, _Taint] = dict(self.root_taints)
        self.module_bound, module_funcs, _, _ = _collect_scope_bindings(tree.body)
        rebound_globals, _ = _collect_rebound_outer_names(tree.body)
        self.module_funcs = {
            k: v for k, v in module_funcs.items() if k not in rebound_globals
        }
        self.checked_calls: set[tuple[int, tuple[tuple[str, _Taint], ...]]] = set()

    def check(self) -> None:
        """Run a fixed-point pass over the module to reject writes and escapes."""
        ctx = _ScopeCtx(
            local_funcs=self.module_funcs,
            local_bound=self.module_bound,
            enclosing_funcs={},
            enclosing_bound=set(),
            global_names=set(),
            nonlocal_names=set(),
            enclosing_env=None,
            scope_kind="module",
            nonlocal_owners={},
        )
        self._check_block(self.tree.body, self.module_env, ctx)

    def _fail(self, node: ast.AST, message: str) -> None:
        lineno = getattr(node, "lineno", 1)
        raise ValueError(f"{self.name}:{lineno}: {message}")

    @staticmethod
    def _set_taint(mapping: dict[str, _Taint], key: str, taint: _Taint) -> _Taint:
        merged = _merge_taint(mapping.get(key), taint)
        assert merged is not None
        mapping[key] = merged
        return merged

    def _bind_name(
        self,
        target: str,
        taint: _Taint,
        env: dict[str, _Taint],
        ctx: _ScopeCtx,
    ) -> None:
        merged = self._set_taint(env, target, taint)
        if target in ctx.global_names:
            self._set_taint(self.module_env, target, merged)
        if target in ctx.nonlocal_names:
            owner = ctx.nonlocal_owners.get(target)
            if owner is not None:
                self._set_taint(owner, target, merged)
            elif ctx.enclosing_env is not None:
                self._set_taint(ctx.enclosing_env, target, merged)

    def _snapshot_taint_envs(
        self, env: dict[str, _Taint], ctx: _ScopeCtx
    ) -> dict[int, dict[str, _Taint]]:
        tracked: dict[int, dict[str, _Taint]] = {
            id(env): dict(env),
            id(self.module_env): dict(self.module_env),
        }
        if ctx.enclosing_env is not None:
            tracked[id(ctx.enclosing_env)] = dict(ctx.enclosing_env)
        for owner in ctx.nonlocal_owners.values():
            tracked[id(owner)] = dict(owner)
        return tracked

    def _check_block(
        self, stmts: list[ast.stmt], env: dict[str, _Taint], ctx: _ScopeCtx
    ) -> None:
        while True:
            before = self._snapshot_taint_envs(env, ctx)
            for stmt in stmts:
                self._check_stmt(stmt, env, ctx)
            if self._snapshot_taint_envs(env, ctx) == before:
                break

    def _check_ann_assign(
        self, stmt: ast.AnnAssign, env, ctx: _ScopeCtx, in_class: bool
    ) -> None:
        if stmt.value is not None:
            rhs_taint = self._eval_expr(stmt.value, env, ctx)
            self._check_target(stmt.target, rhs_taint, env, ctx, in_class)
        elif isinstance(stmt.target, ast.Subscript):
            self._eval_expr(stmt.target.value, env, ctx)
            self._eval_expr(stmt.target.slice, env, ctx)
        elif isinstance(stmt.target, ast.Attribute):
            self._eval_expr(stmt.target.value, env, ctx)
        if ctx.scope_kind in {"module", "class"} and not self.postponed_annotations:
            ann_taint = self._eval_expr(stmt.annotation, env, ctx)
            if stmt.simple and ann_taint is not None:
                self._fail(
                    stmt.annotation,
                    f"unsupported escape of constant {ann_taint[0]}",
                )

    def _check_stmt(
        self, stmt: ast.stmt, env: dict[str, _Taint], ctx: _ScopeCtx
    ) -> None:
        in_class = ctx.scope_kind == "class"
        if isinstance(stmt, ast.Assign):
            self._check_assign(stmt, env, ctx, in_class)
        elif isinstance(stmt, ast.AnnAssign):
            self._check_ann_assign(stmt, env, ctx, in_class)
        elif isinstance(stmt, ast.AugAssign):
            self._check_aug_assign(stmt, env, ctx)
        elif isinstance(stmt, ast.Delete):
            self._check_delete(stmt, env, ctx)
        elif isinstance(stmt, ast.Return):
            if stmt.value is not None:
                ret_taint = self._eval_expr(stmt.value, env, ctx)
                if ret_taint is not None:
                    self._fail(stmt, f"unsupported escape of constant {ret_taint[0]}")
        elif isinstance(stmt, (ast.FunctionDef, ast.AsyncFunctionDef)):
            self._check_func_def(stmt, env, ctx)
        elif isinstance(stmt, ast.ClassDef):
            self._check_class_def(stmt, env, ctx)
        elif isinstance(stmt, (ast.Import, ast.ImportFrom)):
            for alias in stmt.names:
                bound_name = alias.asname or alias.name.split(".", 1)[0]
                if bound_name in self.dependencies:
                    self._fail(stmt, f"unsupported mutation of constant {bound_name}")
        else:
            self._check_compound_or_simple_stmt(stmt, env, ctx)

    def _check_assign(self, stmt, env, ctx, in_class) -> None:
        parallel = isinstance(stmt.value, (ast.Tuple, ast.List)) and not any(
            isinstance(elt, ast.Starred) for elt in stmt.value.elts
        )
        if parallel:
            elem_taints = [self._eval_expr(elt, env, ctx) for elt in stmt.value.elts]
            seq_taint: _Taint | None = None
            for item in elem_taints:
                if item is not None:
                    seq_taint = _merge_taint(seq_taint, _deep_taint(item.root))
            for target in stmt.targets:
                if (
                    isinstance(target, (ast.Tuple, ast.List))
                    and not any(isinstance(elt, ast.Starred) for elt in target.elts)
                    and len(target.elts) == len(elem_taints)
                ):
                    for sub_target, sub_taint in zip(
                        target.elts, elem_taints, strict=True
                    ):
                        self._check_target(sub_target, sub_taint, env, ctx, in_class)
                else:
                    self._check_target(target, seq_taint, env, ctx, in_class)
            return
        rhs_taint = self._eval_expr(stmt.value, env, ctx)
        for target in stmt.targets:
            self._check_target(target, rhs_taint, env, ctx, in_class)

    def _check_aug_assign(self, stmt: ast.AugAssign, env, ctx: _ScopeCtx) -> None:
        rhs_taint = self._eval_expr(stmt.value, env, ctx)
        target = stmt.target
        if isinstance(target, ast.Name):
            if target.id in self.dependencies:
                self._fail(stmt, f"unsupported mutation of constant {target.id}")
            if target.id in env:
                self._fail(
                    stmt, f"unsupported mutation of constant {env[target.id][0]}"
                )
            if rhs_taint is not None:
                self._bind_name(target.id, _deep_taint(rhs_taint.root), env, ctx)
        elif isinstance(target, ast.Subscript):
            base_taint = self._eval_expr(target.value, env, ctx)
            self._eval_expr(target.slice, env, ctx)
            if base_taint is not None:
                self._fail(stmt, f"unsupported mutation of constant {base_taint[0]}")
            if rhs_taint is not None:
                self._fail(stmt, f"unsupported escape of constant {rhs_taint[0]}")
        elif isinstance(target, ast.Attribute):
            base_taint = self._eval_expr(target.value, env, ctx)
            if base_taint is not None:
                self._fail(stmt, f"unsupported mutation of constant {base_taint[0]}")
            if target.attr in self.dependencies:
                self._fail(stmt, f"unsupported mutation of constant {target.attr}")
            if rhs_taint is not None:
                self._fail(stmt, f"unsupported escape of constant {rhs_taint[0]}")

    def _check_delete_target(
        self, stmt: ast.Delete, target: ast.AST, env, ctx: _ScopeCtx
    ) -> None:
        if isinstance(target, (ast.Tuple, ast.List)):
            for elt in target.elts:
                self._check_delete_target(stmt, elt, env, ctx)
        elif isinstance(target, ast.Name) and target.id in self.dependencies:
            self._fail(stmt, f"unsupported mutation of constant {target.id}")
        elif isinstance(target, ast.Subscript):
            base_taint = self._eval_expr(target.value, env, ctx)
            self._eval_expr(target.slice, env, ctx)
            if base_taint is not None:
                self._fail(stmt, f"unsupported mutation of constant {base_taint[0]}")
        elif isinstance(target, ast.Attribute):
            base_taint = self._eval_expr(target.value, env, ctx)
            if base_taint is not None:
                self._fail(stmt, f"unsupported mutation of constant {base_taint[0]}")
            if target.attr in self.dependencies:
                self._fail(stmt, f"unsupported mutation of constant {target.attr}")

    def _check_delete(self, stmt: ast.Delete, env, ctx: _ScopeCtx) -> None:
        for target in stmt.targets:
            self._check_delete_target(stmt, target, env, ctx)

    def _check_subscript_target(
        self,
        target: ast.Subscript,
        rhs_taint: _Taint | None,
        env,
        ctx: _ScopeCtx,
        in_class: bool,
    ) -> None:
        base_taint = self._eval_expr(target.value, env, ctx)
        self._eval_expr(target.slice, env, ctx)
        if base_taint is not None:
            self._fail(target, f"unsupported mutation of constant {base_taint[0]}")
        if rhs_taint is None:
            return
        root = target.value
        while isinstance(root, ast.Subscript):
            root = root.value
        if isinstance(root, ast.Name) and not in_class:
            self._bind_name(root.id, _deep_taint(rhs_taint.root), env, ctx)
        else:
            self._fail(target, f"unsupported escape of constant {rhs_taint[0]}")

    def _check_target(
        self,
        target: ast.AST,
        rhs_taint: _Taint | None,
        env,
        ctx: _ScopeCtx,
        in_class: bool,
    ) -> None:
        if isinstance(target, ast.Name):
            if target in self.initial_targets and target.id in self.dependencies:
                return
            if target.id in self.dependencies:
                self._fail(target, f"unsupported mutation of constant {target.id}")
            if rhs_taint is not None:
                if in_class:
                    self._fail(target, f"unsupported escape of constant {rhs_taint[0]}")
                self._bind_name(target.id, rhs_taint, env, ctx)
        elif isinstance(target, ast.Subscript):
            self._check_subscript_target(target, rhs_taint, env, ctx, in_class)
        elif isinstance(target, ast.Attribute):
            base_taint = self._eval_expr(target.value, env, ctx)
            if base_taint is not None:
                self._fail(target, f"unsupported mutation of constant {base_taint[0]}")
            if target.attr in self.dependencies:
                self._fail(target, f"unsupported mutation of constant {target.attr}")
            if rhs_taint is not None:
                self._fail(target, f"unsupported escape of constant {rhs_taint[0]}")
        elif isinstance(target, (ast.Tuple, ast.List)):
            unpacked = (
                _deep_taint(rhs_taint.root)
                if (rhs_taint and rhs_taint.iter_mutable)
                else None
            )
            for elt in target.elts:
                self._check_target(elt, unpacked, env, ctx, in_class)
        elif isinstance(target, ast.Starred):
            self._check_target(target.value, rhs_taint, env, ctx, in_class)

    def _check_try_stmt(self, stmt: ast.Try | ast.TryStar, env, ctx: _ScopeCtx) -> None:
        self._check_block(stmt.body, env, ctx)
        for handler in stmt.handlers:
            if handler.type is not None:
                self._eval_expr(handler.type, env, ctx)
            if handler.name in self.dependencies:
                self._fail(handler, f"unsupported mutation of constant {handler.name}")
            self._check_block(handler.body, env, ctx)
        self._check_block(stmt.orelse, env, ctx)
        self._check_block(stmt.finalbody, env, ctx)

    def _check_match_stmt(self, stmt: ast.Match, env, ctx: _ScopeCtx) -> None:
        subj_taint = self._eval_expr(stmt.subject, env, ctx)
        for case in stmt.cases:
            names: set[str] = set()
            _collect_pattern_names(case.pattern, names)
            for bound_name in names:
                if bound_name in self.dependencies:
                    self._fail(stmt, f"unsupported mutation of constant {bound_name}")
                if subj_taint is not None:
                    self._bind_name(bound_name, _deep_taint(subj_taint.root), env, ctx)
            if case.guard is not None:
                self._eval_expr(case.guard, env, ctx)
            self._check_block(case.body, env, ctx)

    def _check_compound_or_simple_stmt(
        self, stmt: ast.stmt, env, ctx: _ScopeCtx
    ) -> None:
        in_class = ctx.scope_kind == "class"
        if isinstance(stmt, (ast.For, ast.AsyncFor)):
            iter_taint = self._eval_expr(stmt.iter, env, ctx)
            elem_taint = (
                _deep_taint(iter_taint.root)
                if (iter_taint and iter_taint.iter_mutable)
                else None
            )
            self._check_target(stmt.target, elem_taint, env, ctx, in_class)
            self._check_block(stmt.body, env, ctx)
            self._check_block(stmt.orelse, env, ctx)
        elif isinstance(stmt, (ast.With, ast.AsyncWith)):
            for item in stmt.items:
                ctx_taint = self._eval_expr(item.context_expr, env, ctx)
                if item.optional_vars is not None:
                    self._check_target(
                        item.optional_vars, ctx_taint, env, ctx, in_class
                    )
            self._check_block(stmt.body, env, ctx)
        elif isinstance(stmt, (ast.If, ast.While)):
            self._eval_expr(stmt.test, env, ctx)
            self._check_block(stmt.body, env, ctx)
            self._check_block(stmt.orelse, env, ctx)
        elif isinstance(stmt, (ast.Try, ast.TryStar)):
            self._check_try_stmt(stmt, env, ctx)
        elif isinstance(stmt, ast.Match):
            self._check_match_stmt(stmt, env, ctx)
        elif isinstance(stmt, ast.Expr):
            self._eval_expr(stmt.value, env, ctx)
        elif isinstance(stmt, ast.Assert):
            self._eval_expr(stmt.test, env, ctx)
            if stmt.msg is not None:
                self._eval_expr(stmt.msg, env, ctx)
        elif isinstance(stmt, ast.Raise):
            if stmt.exc is not None:
                self._eval_expr(stmt.exc, env, ctx)
            if stmt.cause is not None:
                self._eval_expr(stmt.cause, env, ctx)

    def _default_param_taints(self, args: ast.arguments, env, ctx) -> dict[str, _Taint]:
        taints: dict[str, _Taint] = {}
        positional = [*args.posonlyargs, *args.args]
        offset = len(positional) - len(args.defaults)
        for index, default in enumerate(args.defaults):
            taint = self._eval_expr(default, env, ctx)
            if taint is not None:
                taints[positional[offset + index].arg] = taint
        for arg, default in zip(args.kwonlyargs, args.kw_defaults, strict=True):
            if default is not None:
                taint = self._eval_expr(default, env, ctx)
                if taint is not None:
                    taints[arg.arg] = taint
        return taints

    def _check_func_annotations(
        self, args: ast.arguments, returns: ast.expr | None, env, ctx
    ) -> None:
        all_args = [*args.posonlyargs, *args.args, *args.kwonlyargs]
        if args.vararg is not None:
            all_args.append(args.vararg)
        if args.kwarg is not None:
            all_args.append(args.kwarg)
        for arg in all_args:
            if arg.annotation is not None:
                ann_taint = self._eval_expr(arg.annotation, env, ctx)
                if ann_taint is not None:
                    self._fail(
                        arg.annotation,
                        f"unsupported escape of constant {ann_taint[0]}",
                    )
        if returns is not None:
            ret_taint = self._eval_expr(returns, env, ctx)
            if ret_taint is not None:
                self._fail(returns, f"unsupported escape of constant {ret_taint[0]}")

    def _child_enclosing_scope(
        self, env: dict[str, _Taint], ctx: _ScopeCtx
    ) -> tuple[
        dict[str, _Taint],
        set[str],
        dict[str, tuple[ast.FunctionDef, dict[str, _Taint], set[str], dict, dict]],
        dict[str, dict[str, _Taint]],
    ]:
        if ctx.scope_kind == "class":
            return (
                ctx.enclosing_env if ctx.enclosing_env is not None else self.module_env,
                ctx.enclosing_bound,
                ctx.enclosing_funcs,
                ctx.nonlocal_owners,
            )
        enclosing_bound = ctx.enclosing_bound | ctx.local_bound
        child_owners = dict(ctx.nonlocal_owners)
        if ctx.scope_kind == "function":
            for name in ctx.local_bound - ctx.global_names - ctx.nonlocal_names:
                child_owners[name] = env
        enclosing_funcs = {
            name: entry
            for name, entry in ctx.enclosing_funcs.items()
            if name not in ctx.local_bound
        }
        for name, fn in ctx.local_funcs.items():
            enclosing_funcs[name] = (
                fn,
                env,
                enclosing_bound,
                enclosing_funcs,
                child_owners,
            )
        return env, enclosing_bound, enclosing_funcs, child_owners

    def _check_func_def(
        self, stmt: ast.FunctionDef | ast.AsyncFunctionDef, env, ctx: _ScopeCtx
    ) -> None:
        if stmt.name in self.dependencies:
            self._fail(stmt, f"unsupported mutation of constant {stmt.name}")
        for decorator in stmt.decorator_list:
            self._eval_expr(decorator, env, ctx)
        if not self.postponed_annotations:
            self._check_func_annotations(stmt.args, stmt.returns, env, ctx)
        default_taints = self._default_param_taints(stmt.args, env, ctx)
        child_env, child_bound, child_funcs, child_owners = self._child_enclosing_scope(
            env, ctx
        )
        self._check_function_body(
            stmt, default_taints, child_env, child_bound, child_funcs, child_owners
        )

    def _check_function_body(
        self,
        func: ast.FunctionDef | ast.AsyncFunctionDef,
        param_taints: dict[str, _Taint],
        enclosing_env: dict[str, _Taint],
        enclosing_bound: set[str],
        enclosing_funcs: dict[
            str, tuple[ast.FunctionDef, dict[str, _Taint], set[str], dict, dict]
        ],
        nonlocal_owners: dict[str, dict[str, _Taint]],
    ) -> None:
        param_names = _function_param_names(func.args)
        local_bound, local_funcs, global_names, nonlocal_names = (
            _collect_scope_bindings(func.body)
        )
        _, rebound_nonlocals = _collect_rebound_outer_names(func.body)
        local_funcs = {
            k: v
            for k, v in local_funcs.items()
            if k not in param_names
            and k not in global_names
            and k not in nonlocal_names
            and k not in rebound_nonlocals
        }
        local_bound |= param_names
        func_env: dict[str, _Taint] = {}
        for key, value in enclosing_env.items():
            if (
                key in nonlocal_names
                or (key not in local_bound and key not in global_names)
                or (key in self.dependencies and key not in param_names)
            ):
                func_env[key] = value
        for key in nonlocal_names:
            owner = nonlocal_owners.get(key)
            if owner is not None and key in owner:
                func_env[key] = _merge_taint(func_env.get(key), owner[key])  # type: ignore[assignment]
        for key in global_names:
            if key in self.module_env:
                func_env[key] = _merge_taint(func_env.get(key), self.module_env[key])  # type: ignore[assignment]
        for key, value in param_taints.items():
            func_env[key] = _merge_taint(func_env.get(key), value)  # type: ignore[assignment]
        cache_key = (id(func), tuple(sorted(func_env.items())))
        if cache_key in self.checked_calls:
            return
        self.checked_calls.add(cache_key)
        body_ctx = _ScopeCtx(
            local_funcs=local_funcs,
            local_bound=local_bound,
            enclosing_funcs=enclosing_funcs,
            enclosing_bound=enclosing_bound,
            global_names=global_names,
            nonlocal_names=nonlocal_names,
            enclosing_env=enclosing_env,
            scope_kind="function",
            nonlocal_owners=nonlocal_owners,
        )
        self._check_block(func.body, func_env, body_ctx)

    def _check_class_def(self, stmt: ast.ClassDef, env, ctx: _ScopeCtx) -> None:
        if stmt.name in self.dependencies:
            self._fail(stmt, f"unsupported mutation of constant {stmt.name}")
        for decorator in stmt.decorator_list:
            self._eval_expr(decorator, env, ctx)
        for base in stmt.bases:
            taint = self._eval_expr(base, env, ctx)
            if taint is not None:
                self._fail(stmt, f"unsupported escape of constant {taint[0]}")
        for keyword in stmt.keywords:
            taint = self._eval_expr(keyword.value, env, ctx)
            if taint is not None:
                self._fail(stmt, f"unsupported escape of constant {taint[0]}")
        class_bound, class_funcs, global_names, nonlocal_names = (
            _collect_scope_bindings(stmt.body)
        )
        outer_env, outer_bound, outer_funcs, outer_owners = self._child_enclosing_scope(
            env, ctx
        )
        class_funcs = {
            k: v
            for k, v in class_funcs.items()
            if k not in global_names
            and k not in nonlocal_names
            and k not in outer_bound
            and k not in self.module_bound
        }
        class_env = {
            key: value for key, value in outer_env.items() if key not in global_names
        }
        for key in nonlocal_names:
            owner = outer_owners.get(key)
            if owner is not None and key in owner:
                class_env[key] = _merge_taint(class_env.get(key), owner[key])  # type: ignore[assignment]
        for key in global_names:
            if key in self.module_env:
                class_env[key] = _merge_taint(class_env.get(key), self.module_env[key])  # type: ignore[assignment]
        class_ctx = _ScopeCtx(
            local_funcs=class_funcs,
            local_bound=class_bound,
            enclosing_funcs=outer_funcs,
            enclosing_bound=outer_bound,
            global_names=global_names,
            nonlocal_names=nonlocal_names,
            enclosing_env=outer_env,
            scope_kind="class",
            nonlocal_owners=outer_owners,
        )
        self._check_block(stmt.body, class_env, class_ctx)

    def _eval_expr(self, node: ast.AST, env, ctx) -> _Taint | None:
        result: _Taint | None = None
        if isinstance(node, ast.Name):
            result = env.get(node.id)
        elif isinstance(node, ast.Attribute):
            val_taint = self._eval_expr(node.value, env, ctx)
            if val_taint is not None:
                self._fail(node, f"unsupported escape of constant {val_taint[0]}")
            if node.attr in self.dependencies:
                result = self.root_taints.get(node.attr)
        elif isinstance(node, ast.Subscript):
            val_taint = self._eval_expr(node.value, env, ctx)
            self._eval_expr(node.slice, env, ctx)
            result = (
                _deep_taint(val_taint.root)
                if (val_taint and val_taint.value_mutable)
                else None
            )
        elif isinstance(node, ast.Call):
            result = self._eval_call(node, env, ctx)
        elif isinstance(node, (ast.Tuple, ast.List, ast.Set)):
            result = self._eval_sequence(node, env, ctx)
        elif isinstance(node, ast.Dict):
            result = self._eval_dict(node, env, ctx)
        elif isinstance(node, ast.IfExp):
            self._eval_expr(node.test, env, ctx)
            result = _merge_taint(
                self._eval_expr(node.body, env, ctx),
                self._eval_expr(node.orelse, env, ctx),
            )
        elif isinstance(node, ast.BoolOp):
            for value in node.values:
                result = _merge_taint(result, self._eval_expr(value, env, ctx))
        else:
            result = self._eval_other_expr(node, env, ctx)
        return result

    def _eval_sequence(self, node, env, ctx) -> _Taint | None:
        merged: _Taint | None = None
        for elt in node.elts:
            if isinstance(elt, ast.Starred):
                taint = self._eval_expr(elt.value, env, ctx)
                if taint is not None and taint.iter_mutable:
                    merged = _merge_taint(merged, _deep_taint(taint.root))
            else:
                taint = self._eval_expr(elt, env, ctx)
                if taint is not None:
                    merged = _merge_taint(merged, _deep_taint(taint.root))
        return merged

    def _eval_dict(self, node: ast.Dict, env, ctx) -> _Taint | None:
        merged: _Taint | None = None
        for key, value in zip(node.keys, node.values, strict=True):
            if key is None:
                taint = self._eval_expr(value, env, ctx)
                if taint is not None and taint.value_mutable:
                    merged = _merge_taint(merged, _dict_taint(taint.root))
            else:
                kt = self._eval_expr(key, env, ctx)
                vt = self._eval_expr(value, env, ctx)
                if kt is not None:
                    merged = _merge_taint(merged, _deep_taint(kt.root))
                if vt is not None:
                    merged = _merge_taint(merged, _dict_taint(vt.root))
        return merged

    def _eval_lambda(self, node: ast.Lambda, env, ctx: _ScopeCtx) -> None:
        default_taints = self._default_param_taints(node.args, env, ctx)
        param_names = _function_param_names(node.args)
        lam_bound = set(param_names)
        _walk_named_exprs(node.body, lam_bound.add)
        lam_env = {
            key: value
            for key, value in env.items()
            if key not in lam_bound or key in self.dependencies
        }
        lam_env.update(default_taints)
        outer_env, outer_bound, outer_funcs, outer_owners = self._child_enclosing_scope(
            env, ctx
        )
        lam_ctx = _ScopeCtx(
            local_funcs={},
            local_bound=lam_bound,
            enclosing_funcs=outer_funcs,
            enclosing_bound=outer_bound,
            global_names=set(),
            nonlocal_names=set(),
            enclosing_env=outer_env,
            scope_kind="function",
            nonlocal_owners=outer_owners,
        )
        body_taint = self._eval_expr(node.body, lam_env, lam_ctx)
        if body_taint is not None:
            self._fail(node, f"unsupported escape of constant {body_taint[0]}")

    def _eval_binop(self, node: ast.BinOp, env, ctx: _ScopeCtx) -> _Taint | None:
        lt = self._eval_expr(node.left, env, ctx)
        rt = self._eval_expr(node.right, env, ctx)
        result: _Taint | None = None
        if isinstance(node.op, ast.BitOr):
            if lt is not None and lt.value_mutable:
                result = _merge_taint(result, _Taint(lt.root, lt.iter_mutable, True))
            if rt is not None and rt.value_mutable:
                result = _merge_taint(result, _Taint(rt.root, rt.iter_mutable, True))
        elif isinstance(node.op, (ast.Add, ast.Sub, ast.BitAnd, ast.BitXor, ast.Mult)):
            if lt is not None and lt.iter_mutable:
                result = _merge_taint(result, _deep_taint(lt.root))
            if rt is not None and rt.iter_mutable:
                result = _merge_taint(result, _deep_taint(rt.root))
        return result

    def _eval_other_expr(self, node: ast.AST, env, ctx: _ScopeCtx) -> _Taint | None:
        result: _Taint | None = None
        if isinstance(node, ast.BinOp):
            result = self._eval_binop(node, env, ctx)
        elif isinstance(node, ast.NamedExpr):
            vt = self._eval_expr(node.value, env, ctx)
            if node.target.id in self.dependencies:
                self._fail(node, f"unsupported mutation of constant {node.target.id}")
            if vt is not None:
                self._bind_name(node.target.id, vt, env, ctx)
                if ctx.walrus_env is not None:
                    self._bind_name(node.target.id, vt, ctx.walrus_env, ctx)
            result = vt
        elif isinstance(
            node, (ast.ListComp, ast.SetComp, ast.DictComp, ast.GeneratorExp)
        ):
            result = self._eval_comprehension(node, env, ctx)
        elif isinstance(node, ast.Lambda):
            self._eval_lambda(node, env, ctx)
        elif isinstance(node, (ast.Yield, ast.YieldFrom)):
            yt = (
                self._eval_expr(node.value, env, ctx)
                if node.value is not None
                else None
            )
            if yt is not None:
                self._fail(node, f"unsupported escape of constant {yt[0]}")
        elif isinstance(node, ast.Await):
            result = self._eval_expr(node.value, env, ctx)
        else:
            for child in ast.iter_child_nodes(node):
                self._eval_expr(child, env, ctx)
        return result

    def _eval_comprehension(self, node, env, ctx: _ScopeCtx) -> _Taint | None:
        outer_env, outer_bound, outer_funcs, outer_owners = self._child_enclosing_scope(
            env, ctx
        )
        comp_env = dict(outer_env if ctx.scope_kind == "class" else env)
        walrus_target = ctx.walrus_env if ctx.walrus_env is not None else env
        comp_targets: set[str] = set()
        comp_ctx = ctx
        for index, gen in enumerate(node.generators):
            iter_taint = self._eval_expr(
                gen.iter, env if index == 0 else comp_env, comp_ctx
            )
            elem_taint = (
                _deep_taint(iter_taint.root)
                if (iter_taint and iter_taint.iter_mutable)
                else None
            )
            gen_names: set[str] = set()
            _collect_target_names(gen.target, gen_names)
            comp_targets |= gen_names
            for name in gen_names:
                if name not in self.dependencies:
                    comp_env.pop(name, None)
            comp_ctx = _ScopeCtx(
                local_funcs={},
                local_bound=set(comp_targets),
                enclosing_funcs=outer_funcs,
                enclosing_bound=outer_bound,
                global_names=ctx.global_names,
                nonlocal_names=ctx.nonlocal_names,
                enclosing_env=outer_env,
                scope_kind="function",
                nonlocal_owners=outer_owners,
                walrus_env=walrus_target,
            )
            self._check_target(gen.target, elem_taint, comp_env, comp_ctx, False)
            for cond in gen.ifs:
                self._eval_expr(cond, comp_env, comp_ctx)
        if isinstance(node, ast.DictComp):
            kt = self._eval_expr(node.key, comp_env, comp_ctx)
            vt = self._eval_expr(node.value, comp_env, comp_ctx)
            merged: _Taint | None = None
            if kt is not None:
                merged = _merge_taint(merged, _deep_taint(kt.root))
            if vt is not None:
                merged = _merge_taint(merged, _dict_taint(vt.root))
            return merged
        et = self._eval_expr(node.elt, comp_env, comp_ctx)
        return _deep_taint(et.root) if et is not None else None

    def _eval_call_args(self, call: ast.Call, env, ctx):
        pos_taints: list[tuple[bool, _Taint | None]] = []
        for arg in call.args:
            if isinstance(arg, ast.Starred):
                pos_taints.append((True, self._eval_expr(arg.value, env, ctx)))
            else:
                pos_taints.append((False, self._eval_expr(arg, env, ctx)))
        kw_taints: list[tuple[str | None, _Taint | None]] = [
            (kw.arg, self._eval_expr(kw.value, env, ctx)) for kw in call.keywords
        ]
        all_taints = [
            taint for _, taint in (*pos_taints, *kw_taints) if taint is not None
        ]
        return pos_taints, kw_taints, all_taints

    def _check_dynamic_builtin_call(self, call: ast.Call, fname: str) -> _Taint | None:
        if fname in _DYNAMIC_EXEC_BUILTINS:
            self._fail(call, f"unsupported dynamic execution via {fname}")
        if fname in _DYNAMIC_NAMESPACE_BUILTINS and not call.args and not call.keywords:
            self._fail(call, f"unsupported dynamic namespace access via {fname}")
        if (
            fname in {"setattr", "delattr"}
            and len(call.args) >= 2
            and isinstance(call.args[1], ast.Constant)
            and call.args[1].value in self.dependencies
        ):
            self._fail(call, f"unsupported mutation of constant {call.args[1].value}")
        if (
            fname == "getattr"
            and len(call.args) >= 2
            and isinstance(call.args[1], ast.Constant)
            and call.args[1].value in self.dependencies
        ):
            return self.root_taints.get(call.args[1].value)
        return None

    def _is_safe_key_callable(self, expr: ast.AST, local_bound: set[str]) -> bool:
        if isinstance(expr, ast.Constant) and expr.value is None:
            return True
        return (
            isinstance(expr, ast.Name)
            and expr.id in _SAFE_SCALAR_BUILTINS
            and expr.id not in local_bound
            and expr.id not in self.module_bound
        )

    def _check_key_callback_escape(
        self,
        call: ast.Call,
        item_taint: _Taint | None,
        local_bound: set[str],
    ) -> None:
        if item_taint is None:
            return
        for kw in call.keywords:
            if kw.arg is None:
                self._fail(call, f"unsupported escape of constant {item_taint[0]}")
            if kw.arg == "key" and not self._is_safe_key_callable(
                kw.value, local_bound
            ):
                self._fail(call, f"unsupported escape of constant {item_taint[0]}")

    @staticmethod
    def _eval_dict_builtin(
        pos_taints: list[tuple[bool, _Taint | None]],
        kw_taints: list[tuple[str | None, _Taint | None]],
    ) -> _Taint | None:
        merged: _Taint | None = None
        for _, taint in pos_taints:
            if taint is not None and (taint.iter_mutable or taint.value_mutable):
                merged = _merge_taint(merged, _dict_taint(taint.root))
        for key, taint in kw_taints:
            if taint is not None and (key is not None or taint.value_mutable):
                merged = _merge_taint(merged, _dict_taint(taint.root))
        return merged

    @staticmethod
    def _eval_defaulting_builtin(
        fname: str,
        pos_taints: list[tuple[bool, _Taint | None]],
        kw_taints: list[tuple[str | None, _Taint | None]],
    ) -> _Taint | None:
        merged: _Taint | None = None
        if pos_taints:
            _, first = pos_taints[0]
            if first is not None and first.iter_mutable:
                merged = _merge_taint(merged, _deep_taint(first.root))
            for is_star, taint in pos_taints[1:]:
                if taint is None:
                    continue
                if not is_star:
                    merged = _merge_taint(merged, taint)
                elif taint.iter_mutable:
                    merged = _merge_taint(merged, _deep_taint(taint.root))
        for key, taint in kw_taints:
            if taint is None:
                continue
            if fname == "sum" and key == "start":
                merged = _merge_taint(merged, taint)
            elif key is None and taint.value_mutable:
                merged = _merge_taint(merged, _deep_taint(taint.root))
        return merged

    def _eval_minmax_builtin(
        self,
        call: ast.Call,
        pos_taints: list[tuple[bool, _Taint | None]],
        kw_taints: list[tuple[str | None, _Taint | None]],
        local_bound: set[str],
    ) -> _Taint | None:
        has_star = any(is_star for is_star, _ in pos_taints)
        direct_pos = len(pos_taints) >= 2 or has_star
        item_taint: _Taint | None = None
        for is_star, taint in pos_taints:
            if taint is None:
                continue
            if not is_star and direct_pos:
                item_taint = _merge_taint(item_taint, taint)
            elif taint.iter_mutable:
                item_taint = _merge_taint(item_taint, _deep_taint(taint.root))
        merged = item_taint
        for key, taint in kw_taints:
            if taint is None:
                continue
            if key == "default":
                merged = _merge_taint(merged, taint)
            elif key == "key":
                self._fail(call, f"unsupported escape of constant {taint.root}")
            elif key is None and taint.value_mutable:
                merged = _merge_taint(merged, _deep_taint(taint.root))
        self._check_key_callback_escape(call, item_taint, local_bound)
        return merged

    def _eval_safe_element_builtin(
        self,
        call: ast.Call,
        fname: str,
        pos_taints: list[tuple[bool, _Taint | None]],
        kw_taints: list[tuple[str | None, _Taint | None]],
        all_taints: list[_Taint],
        local_bound: set[str],
    ) -> _Taint | None:
        if fname == "dict":
            return self._eval_dict_builtin(pos_taints, kw_taints)
        if fname in {"next", "sum"}:
            return self._eval_defaulting_builtin(fname, pos_taints, kw_taints)
        if fname in {"min", "max"}:
            return self._eval_minmax_builtin(call, pos_taints, kw_taints, local_bound)
        if fname == "iter":
            if len(pos_taints) >= 2 and pos_taints[0][1] is not None:
                self._fail(
                    call, f"unsupported escape of constant {pos_taints[0][1].root}"
                )
            deep = next((t for t in all_taints if t.iter_mutable), None)
            return _deep_taint(deep.root) if deep is not None else None
        deep = next((t for t in all_taints if t.iter_mutable), None)
        deep_taint = _deep_taint(deep.root) if deep is not None else None
        if fname == "sorted":
            self._check_key_callback_escape(call, deep_taint, local_bound)
        return deep_taint

    @staticmethod
    def _is_safe_scalar_call(fname: str, call: ast.Call) -> bool:
        if fname in _SAFE_SCALAR_BUILTINS:
            return True
        return (
            fname == "type"
            and len(call.args) == 1
            and not call.keywords
            and not isinstance(call.args[0], ast.Starred)
        )

    def _eval_name_call(
        self,
        call: ast.Call,
        fname: str,
        env,
        ctx: _ScopeCtx,
        pos_taints,
        kw_taints,
        all_taints,
    ) -> _Taint | None:
        visible_bound = ctx.local_bound | ctx.enclosing_bound | self.module_bound
        is_builtin = (
            fname not in self.module_bound
            if fname in ctx.global_names
            else fname not in visible_bound
        )
        if is_builtin:
            dyn = self._check_dynamic_builtin_call(call, fname)
            if dyn is not None:
                return dyn
        if not all_taints:
            return None
        if is_builtin and self._is_safe_scalar_call(fname, call):
            return None
        if is_builtin and fname in _SAFE_ELEMENT_BUILTINS:
            return self._eval_safe_element_builtin(
                call, fname, pos_taints, kw_taints, all_taints, visible_bound
            )
        resolved = self._resolve_callable(fname, env, ctx)
        if resolved is not None:
            target_func, target_env, target_bound, target_funcs, target_owners = (
                resolved
            )
            param_taints = _bind_call_taints(target_func, call, pos_taints, kw_taints)
            self._check_function_body(
                target_func,
                param_taints,
                target_env,
                target_bound,
                target_funcs,
                target_owners,
            )
            return None
        self._fail(call, f"unsupported escape of constant {all_taints[0][0]}")
        return None

    def _resolve_callable(
        self, fname: str, env: dict[str, _Taint], ctx: _ScopeCtx
    ) -> tuple[ast.FunctionDef, dict[str, _Taint], set[str], dict, dict] | None:
        if fname in ctx.global_names:
            mod_fn = None if fname in ctx.local_bound else self.module_funcs.get(fname)
            return (
                (mod_fn, self.module_env, self.module_bound, {}, {}) if mod_fn else None
            )
        if fname in ctx.nonlocal_names:
            return None if fname in ctx.local_bound else ctx.enclosing_funcs.get(fname)
        local_fn = ctx.local_funcs.get(fname)
        if local_fn is not None:
            child_env, child_bound, child_funcs, child_owners = (
                self._child_enclosing_scope(env, ctx)
            )
            return (local_fn, child_env, child_bound, child_funcs, child_owners)
        if fname in ctx.local_bound:
            return None
        enclosing_entry = ctx.enclosing_funcs.get(fname)
        if enclosing_entry is not None:
            return enclosing_entry
        mod_fn = None if fname in ctx.enclosing_bound else self.module_funcs.get(fname)
        return (mod_fn, self.module_env, self.module_bound, {}, {}) if mod_fn else None

    def _eval_call(self, call: ast.Call, env, ctx) -> _Taint | None:
        if isinstance(call.func, ast.Attribute):
            recv_taint = self._eval_expr(call.func.value, env, ctx)
            pos_taints, _, all_taints = self._eval_call_args(call, env, ctx)
            if recv_taint is not None:
                return self._eval_tracked_method_call(
                    call, recv_taint, pos_taints, all_taints
                )
            if all_taints:
                self._fail(call, f"unsupported escape of constant {all_taints[0][0]}")
            return None

        pos_taints, kw_taints, all_taints = self._eval_call_args(call, env, ctx)
        if isinstance(call.func, ast.Name):
            return self._eval_name_call(
                call, call.func.id, env, ctx, pos_taints, kw_taints, all_taints
            )

        func_taint = self._eval_expr(call.func, env, ctx)
        if func_taint is not None:
            self._fail(call, f"unsupported escape of constant {func_taint[0]}")
        if all_taints:
            self._fail(call, f"unsupported escape of constant {all_taints[0][0]}")
        return None

    def _eval_tracked_method_call(
        self,
        call: ast.Call,
        recv_taint: _Taint,
        pos_taints: list[tuple[bool, _Taint | None]],
        all_taints: list[_Taint],
    ) -> _Taint | None:
        assert isinstance(call.func, ast.Attribute)
        method = call.func.attr
        if method in _SAFE_SCALAR_METHODS:
            return None
        if method == "keys":
            return (
                _Taint(recv_taint.root, False, False)
                if recv_taint.value_mutable
                else None
            )
        if method in _SAFE_ELEMENT_METHODS:
            return self._eval_safe_element_method(
                method, recv_taint, pos_taints, all_taints
            )
        self._fail(call, f"unsupported mutation of constant {recv_taint.root}")
        return None

    @staticmethod
    def _eval_safe_element_method(
        method: str,
        recv_taint: _Taint,
        pos_taints: list[tuple[bool, _Taint | None]],
        all_taints: list[_Taint],
    ) -> _Taint | None:
        if method == "copy":
            return recv_taint if recv_taint.value_mutable else None
        if method == "get":
            val = _deep_taint(recv_taint.root) if recv_taint.value_mutable else None
            return _merge_taint(val, pos_taints[1][1]) if len(pos_taints) >= 2 else val
        if method in {"values", "items"}:
            return _deep_taint(recv_taint.root) if recv_taint.value_mutable else None
        if recv_taint.iter_mutable:
            return _deep_taint(recv_taint.root)
        deep = next((t for t in all_taints if t.iter_mutable), None)
        return _deep_taint(deep.root) if deep is not None else None


def _reject_constant_mutations(tree, name, dependencies, dep_values, initial_targets):
    """Reject writes, mutating aliases, and unsupported escapes of ledger constants.

    This is conservative across scopes and branches: a possible mutation or
    escape is unsupported, even when static analysis cannot prove that it will
    execute.
    """
    _ConstantMutationChecker(
        tree, name, dependencies, dep_values, initial_targets
    ).check()


def _counter_records(root, name, section, ledger, attribute):
    payload = _load(root, name)
    totals = Counter()
    records = []
    groups = _container(payload[section], dict, name, section)
    for group, counters in groups.items():
        for kind, count in _container(
            counters, dict, name, f"{section}/{group}"
        ).items():
            if type(count) is not int or count <= 0:
                raise ValueError(f"{name}: non-positive counter {group}/{kind}")
            totals[kind] += count
            records.append(
                _record(
                    ledger,
                    f"{group}/{kind}",
                    name,
                    occurrences=count,
                    **{attribute: group},
                )
            )
    if dict(totals) != _container(payload["totals"], dict, name, "totals"):
        raise ValueError(f"{name}: totals disagree with counters")
    return records


def _schema_records(root):
    payload = _load(root, SCHEMA)
    records = []
    groups = _container(payload["groups"], dict, SCHEMA, "groups")
    for group, metadata in groups.items():
        _container(metadata, dict, SCHEMA, f"groups/{group}")
    sections = set(payload) - {
        "description",
        "baseline_commit",
        "groups",
        "validator_warning_swallows",
        "doc_required_when_pending_from_yaml",
    }
    for section in sorted(sections):
        categories = _container(payload[section], dict, SCHEMA, section)
        for category, fields in categories.items():
            _container(fields, dict, SCHEMA, f"{section}/{category}")
            if category == "summary_counts":
                continue
            for field, group in fields.items():
                attributes = {"group": group, "category": category}
                if "owner_issue" in groups[group]:
                    attributes["owner_issue"] = groups[group]["owner_issue"]
                records.append(
                    _record(
                        "S",
                        f"{section}/{category}/{field}",
                        SCHEMA,
                        **attributes,
                    )
                )
    for section in (
        "validator_warning_swallows",
        "doc_required_when_pending_from_yaml",
    ):
        for field, value in _container(
            payload[section], dict, SCHEMA, section
        ).items():
            attributes = {"group": section}
            if isinstance(value, dict) and "owner_issue" in value:
                attributes["owner_issue"] = value["owner_issue"]
            records.append(
                _record("S", f"{section}/{field}", SCHEMA, **attributes)
            )
    return records


def _json_records(root):
    records = _counter_records(
        root,
        "scripts/lint/rust_optional_reads_baseline.json",
        "functions",
        "R",
        "function",
    )
    records += _counter_records(
        root,
        "scripts/lint/fortran_literals_baseline.json",
        "files",
        "L",
        "file",
    )
    name = "scripts/lint/fortran_uninit_baseline.json"
    payload = _load(root, name)
    entries = _entries(payload, name)
    if len(entries) != payload["entry_count"]:
        raise ValueError(f"{name}: entry_count disagrees with entries")
    for item in entries:
        identifier = "::".join(item[key] for key in ("file", "proc", "var", "kind"))
        records.append(_record("U", identifier, name, file=item["file"]))
    records += _schema_records(root)
    for item in _entries(_load(root, MUTATIONS), MUTATIONS):
        for key, expected in (("anchors", list), ("mutations", dict)):
            _container(
                item[key], expected, MUTATIONS, f"entries/{item['id']}/{key}"
            )
        records.append(
            _record(
                "M",
                item["id"],
                MUTATIONS,
                category=item["category"],
                owner_issue=item["owner_issue"],
                slices=len(item["anchors"]) * len(item["mutations"]),
            )
        )
    name = "scripts/lint/fortran_snan_expected_failures.json"
    for item in _entries(_load(root, name), name):
        records.append(_record("N", item["node"], name, owner_issue=item["issue"]))
    return records


def _rust_list(source, name):
    matches = re.findall(
        rf"\bconst\s+{name}\s*:[^=]+?=\s*&\[(.*?)\];",
        source,
        re.DOTALL,
    )
    if len(matches) != 1:
        raise ValueError(f"{JACOBIAN}: expected one literal array {name}")
    # The supported grammar is a comma-separated list of strings or pairs.
    body = re.sub(r"//[^\n]*", "", matches[0]).strip()
    token = rf"(?:{STRING}|\(\s*{STRING}\s*,\s*(?:{STRING}|[0-9]+)\s*,?\s*\))"
    values = []
    while body:
        match = re.match(rf"({token})\s*(?:,\s*|$)", body)
        if not match:
            raise ValueError(f"{JACOBIAN}: unsupported syntax in {name}: {body[:80]}")
        values.append(ast.literal_eval(match[1]))
        body = body[match.end() :]
    return values


def _jacobian_records(root):
    source = (root / JACOBIAN).read_text(encoding="utf-8")
    records = []
    for ledger, name in (
        ("J1", "KNOWN_DEAD_KEYS"),
        ("J2", "KNOWN_CLOBBERED_SPARTACUS_LAYERS"),
        ("J3", "KNOWN_NON_UNIT_DELTAS"),
        ("J0-multi", "REVIEWED_MULTI_OWNER_SLOTS"),
        ("J0-nan", "KNOWN_BASELINE_NAN_SLOTS"),
    ):
        for value in _rust_list(source, name):
            if ledger in {"J2", "J3"}:
                second_type = int if ledger == "J2" else str
                if not (
                    isinstance(value, tuple)
                    and len(value) == 2
                    and isinstance(value[0], str)
                    and type(value[1]) is second_type
                ):
                    raise ValueError(f"{JACOBIAN}: unsupported entry in {name}")
            elif not isinstance(value, str):
                raise ValueError(f"{JACOBIAN}: expected string in {name}")
            identifier = (
                "::".join(map(str, value)) if isinstance(value, tuple) else value
            )
            records.append(_record(ledger, identifier, JACOBIAN))
    return records


def _observer_records(root):
    values = _python_values(
        root,
        OBSERVER,
        (
            "REVIEWED_UNBRIDGED_COMPONENTS",
            "REVIEWED_DRIVER_EXCLUDED_COMPONENTS",
        ),
    )
    expected = Counter()
    records = []
    for name, entries in values.items():
        for (table, field), reason in _container(entries, dict, OBSERVER, name).items():
            records.append(_record("O", f"{table}.{field}", OBSERVER))
            expected[table, field, reason] += 1
            if name == "REVIEWED_UNBRIDGED_COMPONENTS":
                aggregate = {"heat_state": "heatState", "stebbs_state": "stebbsState"}
                expected[
                    "suews_state", f"{aggregate[table]}%{field}".lower(), reason
                ] += 1
    source = (root / MANIFEST).read_text(encoding="utf-8")
    actual = Counter()
    for table, body in re.findall(
        r"pub const OBS_FIELDS_(\w+): &\[ObsFieldDescriptor\] = &\[(.*?)^\];",
        source,
        re.DOTALL | re.MULTILINE,
    ):
        for block in re.findall(r"ObsFieldDescriptor\s*\{(.*?)\},", body, re.DOTALL):
            if not re.search(r"bridged:\s*false", block):
                continue
            path = re.search(rf"path:\s*({STRING})", block)
            reason = re.search(
                rf"unbridged_reason:\s*Some\(\s*({STRING})\s*,?\s*\)", block
            )
            if not path or not reason:
                raise ValueError(f"{MANIFEST}: unsupported excluded descriptor")
            # Fortran identifiers are case-insensitive; the generator keys its
            # exclusions in lower case but preserves source spelling in paths.
            actual[
                table.lower(), json.loads(path[1]).lower(), json.loads(reason[1])
            ] += 1
    if sum(actual.values()) != len(re.findall(r"bridged:\s*false", source)):
        raise ValueError(f"{MANIFEST}: unparsed excluded descriptors")
    if actual != expected:
        raise ValueError(
            f"{MANIFEST}: generated exclusions disagree with canonical source; "
            f"missing={list((expected - actual).elements())}; "
            f"extra={list((actual - expected).elements())}"
        )
    return records


def _python_ledger_records(root):
    records = []
    for ledger, path, name in (
        (
            "T1",
            LEGACY_TABLE_ROUNDTRIP,
            "_SENTINEL_CANONICALISED_COLS",
        ),
        ("T2", LEGACY_TABLE_ROUNDTRIP, "_MLM_ALLOWED"),
        ("Z", "scripts/lint/check_saved_fortran_locals.py", "ALLOWED"),
        ("X1", OPTION_SWEEP, "OPTION_VALUES_XFAIL"),
    ):
        values = _python_values(root, path, (name,))[name]
        if ledger in {"Q", "T2", "Z", "X1"}:
            _container(values, dict, path, name)
        elif not isinstance(values, (set, list, tuple)):
            raise ValueError(f"{path}: {name} must be a collection")
        if ledger == "T2":
            keys = [
                f"{version}/{field}"
                for version, fields in values.items()
                for field in fields
            ]
        else:
            keys = values
        if ledger == "Z":
            for key in keys:
                if not (
                    isinstance(key, tuple)
                    and len(key) == 2
                    and all(isinstance(part, str) for part in key)
                ):
                    raise ValueError(
                        f"{path}: unsupported entry key in {name}: {key!r}"
                    )
        for key in sorted(keys):
            identifier = "::".join(map(str, key)) if isinstance(key, tuple) else key
            attributes = {"owner_issue": values[key]} if ledger == "Z" else {}
            records.append(_record(ledger, identifier, path, **attributes))
    return records


_UnitEnv = dict[str, set[str]]


def _copy_unittest_env(env: _UnitEnv) -> _UnitEnv:
    return {key: set(values) for key, values in env.items() if values}


def _update_unittest_env(target: _UnitEnv, source: _UnitEnv) -> None:
    for key, values in source.items():
        if values:
            target.setdefault(key, set()).update(values)


def _classify_unittest_expr(expr: ast.AST, env: _UnitEnv) -> set[str]:
    if isinstance(expr, ast.Name) and isinstance(expr.ctx, ast.Load):
        return set(env.get(expr.id, ()))
    if isinstance(expr, ast.NamedExpr):
        return _classify_unittest_expr(expr.value, env)
    if isinstance(expr, ast.IfExp):
        return _classify_unittest_expr(expr.body, env) | _classify_unittest_expr(
            expr.orelse, env
        )
    if isinstance(expr, ast.BoolOp):
        out: set[str] = set()
        for value in expr.values:
            out.update(_classify_unittest_expr(value, env))
        return out
    if isinstance(expr, ast.Attribute):
        bases = _classify_unittest_expr(expr.value, env)
        out = set()
        if "unittest" in bases and expr.attr == "case":
            out.add("unittest_case")
        if ("unittest" in bases or "unittest_case" in bases) and (
            expr.attr == "expectedFailure"
        ):
            out.add("expected_failure")
        return out
    return set()


@dataclass(frozen=True)
class _UnitScope:
    scope_kind: str
    non_class_env: _UnitEnv
    global_names: frozenset[str] = frozenset()
    nonlocal_names: frozenset[str] = frozenset()
    enclosing_env: _UnitEnv | None = None
    nonlocal_owners: dict[str, _UnitEnv] | None = None
    walrus_env: _UnitEnv | None = None
    class_own_env: _UnitEnv | None = None
    inherited_env: _UnitEnv | None = None
    walrus_class_own_env: _UnitEnv | None = None
    can_shadow: bool = True


class _UnittestExpectedFailureFinder:
    """Find unittest.expectedFailure decorator and call registrations by scope.

    Alias propagation within a single lexical scope is monotone (conservative
    and flow-insensitive), while parameter, comprehension-target, class, and
    inner-scope local bindings respect Python lexical scoping.
    """

    def __init__(self, tree: ast.Module) -> None:
        self.tree = tree
        self.postponed_annotations = _has_future_annotations(tree)
        self.sites: list[ast.AST] = []
        self._seen_sites: set[int] = set()
        self.module_env: _UnitEnv = {}

    def _record_site(self, node: ast.AST) -> None:
        if id(node) not in self._seen_sites:
            self._seen_sites.add(id(node))
            self.sites.append(node)

    @staticmethod
    def _add_kinds(mapping: _UnitEnv, name: str, kinds: set[str]) -> None:
        mapping.setdefault(name, set()).update(kinds)

    def _bind_class_local(
        self, name: str, kinds: set[str], env: _UnitEnv, scope: _UnitScope
    ) -> None:
        assert scope.class_own_env is not None
        if kinds:
            self._add_kinds(scope.class_own_env, name, kinds)
            if scope.can_shadow:
                env[name] = set(scope.class_own_env[name])
            else:
                self._add_kinds(env, name, kinds)
        elif scope.can_shadow:
            if name in scope.class_own_env:
                env[name] = set(scope.class_own_env[name])
            else:
                env.pop(name, None)

    def _bind_name(
        self, name: str, kinds: set[str], env: _UnitEnv, scope: _UnitScope
    ) -> None:
        if (
            scope.class_own_env is not None
            and name not in scope.global_names
            and name not in scope.nonlocal_names
        ):
            self._bind_class_local(name, kinds, env, scope)
            return
        if not kinds:
            return
        self._add_kinds(env, name, kinds)
        if name in scope.global_names:
            self._add_kinds(self.module_env, name, kinds)
        if name in scope.nonlocal_names:
            owner = (
                scope.nonlocal_owners.get(name)
                if scope.nonlocal_owners is not None
                else None
            )
            if owner is not None:
                self._add_kinds(owner, name, kinds)
            elif scope.enclosing_env is not None:
                self._add_kinds(scope.enclosing_env, name, kinds)

    def _sync_class_env(self, env: _UnitEnv, scope: _UnitScope) -> None:
        if scope.class_own_env is not None:
            _update_unittest_env(env, scope.class_own_env)
        for name in scope.global_names:
            if name in self.module_env:
                self._add_kinds(env, name, self.module_env[name])
        owners = scope.nonlocal_owners or {}
        for name in scope.nonlocal_names:
            owner = owners.get(name)
            if owner is not None and name in owner:
                self._add_kinds(env, name, owner[name])

    def _build_class_env(self, inherited_env: _UnitEnv, scope: _UnitScope) -> _UnitEnv:
        class_env = _copy_unittest_env(inherited_env)
        self._sync_class_env(class_env, scope)
        return class_env

    def _snapshot_unit_envs(
        self, env: _UnitEnv, scope: _UnitScope
    ) -> dict[int, _UnitEnv]:
        primary = scope.class_own_env if scope.class_own_env is not None else env
        tracked: dict[int, _UnitEnv] = {
            id(primary): _copy_unittest_env(primary),
            id(self.module_env): _copy_unittest_env(self.module_env),
        }
        if scope.enclosing_env is not None:
            tracked[id(scope.enclosing_env)] = _copy_unittest_env(scope.enclosing_env)
        if scope.nonlocal_owners is not None:
            for owner in scope.nonlocal_owners.values():
                tracked[id(owner)] = _copy_unittest_env(owner)
        return tracked

    def collect(self) -> list[ast.AST]:
        scope = _UnitScope("module", self.module_env, nonlocal_owners={})
        self._walk_scope(self.tree.body, self.module_env, scope)
        return self.sites

    def _walk_scope(
        self,
        stmts: list[ast.stmt],
        env: _UnitEnv,
        scope: _UnitScope,
        inherited_env: _UnitEnv | None = None,
    ) -> None:
        while True:
            before = self._snapshot_unit_envs(env, scope)
            before_sites = len(self.sites)
            pass_env = (
                self._build_class_env(inherited_env, scope)
                if inherited_env is not None
                else env
            )
            for stmt in stmts:
                self._walk_stmt(stmt, pass_env, scope)
            if (
                self._snapshot_unit_envs(env, scope) == before
                and len(self.sites) == before_sites
            ):
                break

    def _scan_and_collect_defaults(
        self, args: ast.arguments, env: _UnitEnv, scope: _UnitScope
    ) -> _UnitEnv:
        param_envs: _UnitEnv = {}
        positional = [*args.posonlyargs, *args.args]
        offset = len(positional) - len(args.defaults)
        for index, default in enumerate(args.defaults):
            self._scan_expr(default, env, scope)
            kinds = _classify_unittest_expr(default, env)
            if kinds:
                param_envs[positional[offset + index].arg] = kinds
        for arg, default in zip(args.kwonlyargs, args.kw_defaults, strict=True):
            if default is not None:
                self._scan_expr(default, env, scope)
                kinds = _classify_unittest_expr(default, env)
                if kinds:
                    param_envs[arg.arg] = kinds
        return param_envs

    def _scan_comprehension(
        self,
        expr: ast.ListComp | ast.SetComp | ast.DictComp | ast.GeneratorExp,
        env: _UnitEnv,
        scope: _UnitScope,
    ) -> None:
        self._scan_expr(expr.generators[0].iter, env, scope)
        comp_targets: set[str] = set()
        for gen in expr.generators:
            _collect_target_names(gen.target, comp_targets)
        body_base = scope.non_class_env if scope.scope_kind == "class" else env
        comp_env: _UnitEnv = {
            k: set(v) for k, v in body_base.items() if k not in comp_targets
        }
        target_walrus = scope.walrus_env if scope.walrus_env is not None else env
        comp_scope = _UnitScope(
            scope_kind="function",
            non_class_env=comp_env,
            global_names=scope.global_names,
            nonlocal_names=scope.nonlocal_names,
            enclosing_env=scope.enclosing_env,
            nonlocal_owners=scope.nonlocal_owners,
            walrus_env=target_walrus,
            walrus_class_own_env=scope.walrus_class_own_env or scope.class_own_env,
        )
        while True:
            before_comp = _copy_unittest_env(comp_env)
            before_walrus = _copy_unittest_env(target_walrus)
            before_sites = len(self.sites)
            for index, gen in enumerate(expr.generators):
                if index > 0:
                    self._scan_expr(gen.iter, comp_env, comp_scope)
                for cond in gen.ifs:
                    self._scan_expr(cond, comp_env, comp_scope)
            if isinstance(expr, ast.DictComp):
                self._scan_expr(expr.key, comp_env, comp_scope)
                self._scan_expr(expr.value, comp_env, comp_scope)
            else:
                self._scan_expr(expr.elt, comp_env, comp_scope)
            if (
                comp_env == before_comp
                and target_walrus == before_walrus
                and len(self.sites) == before_sites
            ):
                break

    def _scan_lambda(self, expr: ast.Lambda, env: _UnitEnv, scope: _UnitScope) -> None:
        default_envs = self._scan_and_collect_defaults(expr.args, env, scope)
        outer_non_class = scope.non_class_env if scope.scope_kind == "class" else env
        param_names = _function_param_names(expr.args)
        lam_bound = set(param_names)
        _walk_named_exprs(expr.body, lam_bound.add)
        lam_env: _UnitEnv = {
            k: set(v) for k, v in outer_non_class.items() if k not in lam_bound
        }
        _update_unittest_env(lam_env, default_envs)
        lam_owners = dict(scope.nonlocal_owners or {})
        for name in lam_bound:
            lam_owners[name] = lam_env
        lam_scope = _UnitScope(
            "function",
            lam_env,
            enclosing_env=outer_non_class,
            nonlocal_owners=lam_owners,
        )
        while True:
            before_lam = _copy_unittest_env(lam_env)
            before_sites = len(self.sites)
            self._scan_expr(expr.body, lam_env, lam_scope)
            if lam_env == before_lam and len(self.sites) == before_sites:
                break

    def _scan_short_circuit_expr(
        self,
        expr: ast.IfExp | ast.BoolOp | ast.Compare,
        env: _UnitEnv,
        scope: _UnitScope,
    ) -> None:
        no_shadow = replace(scope, can_shadow=False)
        if isinstance(expr, ast.IfExp):
            self._scan_expr(expr.test, env, scope)
            self._scan_expr(expr.body, env, no_shadow)
            self._scan_expr(expr.orelse, env, no_shadow)
        elif isinstance(expr, ast.BoolOp):
            for index, value in enumerate(expr.values):
                self._scan_expr(value, env, scope if index == 0 else no_shadow)
        else:
            self._scan_expr(expr.left, env, scope)
            for index, comp in enumerate(expr.comparators):
                self._scan_expr(comp, env, scope if index == 0 else no_shadow)

    def _scan_expr(self, expr: ast.AST, env: _UnitEnv, scope: _UnitScope) -> None:
        if isinstance(expr, ast.Call):
            self._scan_expr(expr.func, env, scope)
            if "expected_failure" in _classify_unittest_expr(expr.func, env):
                self._record_site(expr)
            for arg in expr.args:
                self._scan_expr(arg, env, scope)
            for kw in expr.keywords:
                self._scan_expr(kw.value, env, scope)
        elif isinstance(expr, ast.NamedExpr):
            self._scan_expr(expr.value, env, scope)
            kinds = _classify_unittest_expr(expr.value, env)
            self._bind_name(expr.target.id, kinds, env, scope)
            if scope.walrus_env is not None:
                walrus_scope = replace(
                    scope,
                    class_own_env=scope.walrus_class_own_env,
                    can_shadow=False,
                )
                self._bind_name(expr.target.id, kinds, scope.walrus_env, walrus_scope)
        elif isinstance(expr, ast.Lambda):
            self._scan_lambda(expr, env, scope)
        elif isinstance(
            expr, (ast.ListComp, ast.SetComp, ast.DictComp, ast.GeneratorExp)
        ):
            self._scan_comprehension(expr, env, scope)
        elif (
            isinstance(expr, (ast.IfExp, ast.BoolOp, ast.Compare))
            and scope.class_own_env is not None
            and scope.can_shadow
        ):
            self._scan_short_circuit_expr(expr, env, scope)
        else:
            for child in ast.iter_child_nodes(expr):
                self._scan_expr(child, env, scope)

    def _scan_decorators(
        self, decorators: list[ast.expr], env: _UnitEnv, scope: _UnitScope
    ) -> None:
        for dec in decorators:
            self._scan_expr(dec, env, scope)
            if "expected_failure" in _classify_unittest_expr(dec, env):
                self._record_site(dec)

    def _bind_target(
        self, target: ast.AST, kinds: set[str], env: _UnitEnv, scope: _UnitScope
    ) -> None:
        if isinstance(target, ast.Name):
            self._bind_name(target.id, kinds, env, scope)
        elif isinstance(target, (ast.Tuple, ast.List)):
            for elt in target.elts:
                self._bind_target(elt, set(), env, scope)
        elif isinstance(target, ast.Starred):
            self._bind_target(target.value, set(), env, scope)
        else:
            self._scan_expr(target, env, scope)

    def _handle_import(
        self, stmt: ast.Import, env: _UnitEnv, scope: _UnitScope
    ) -> None:
        for alias in stmt.names:
            bound = alias.asname or alias.name.split(".", 1)[0]
            if alias.name == "unittest":
                self._bind_name(bound, {"unittest"}, env, scope)
            elif alias.name == "unittest.case":
                kind = "unittest_case" if alias.asname else "unittest"
                self._bind_name(bound, {kind}, env, scope)
            else:
                self._bind_name(bound, set(), env, scope)

    def _handle_import_from(
        self, stmt: ast.ImportFrom, env: _UnitEnv, scope: _UnitScope
    ) -> None:
        for alias in stmt.names:
            if alias.name == "*":
                if stmt.level == 0 and stmt.module == "unittest":
                    self._bind_name("expectedFailure", {"expected_failure"}, env, scope)
                    self._bind_name("case", {"unittest_case"}, env, scope)
                elif stmt.level == 0 and stmt.module == "unittest.case":
                    self._bind_name("expectedFailure", {"expected_failure"}, env, scope)
                continue
            bound = alias.asname or alias.name
            kinds: set[str] = set()
            if stmt.level == 0 and stmt.module == "unittest":
                if alias.name == "expectedFailure":
                    kinds = {"expected_failure"}
                elif alias.name == "case":
                    kinds = {"unittest_case"}
            elif (
                stmt.level == 0
                and stmt.module == "unittest.case"
                and alias.name == "expectedFailure"
            ):
                kinds = {"expected_failure"}
            self._bind_name(bound, kinds, env, scope)

    def _handle_assign(
        self, stmt: ast.Assign, env: _UnitEnv, scope: _UnitScope
    ) -> None:
        parallel = isinstance(stmt.value, (ast.Tuple, ast.List)) and not any(
            isinstance(elt, ast.Starred) for elt in stmt.value.elts
        )
        if parallel:
            kinds_list: list[set[str]] = []
            for elt in stmt.value.elts:
                self._scan_expr(elt, env, scope)
                kinds_list.append(_classify_unittest_expr(elt, env))
            for target in stmt.targets:
                if (
                    isinstance(target, (ast.Tuple, ast.List))
                    and not any(isinstance(elt, ast.Starred) for elt in target.elts)
                    and len(target.elts) == len(kinds_list)
                ):
                    for sub_target, sub_kinds in zip(
                        target.elts, kinds_list, strict=True
                    ):
                        self._bind_target(sub_target, sub_kinds, env, scope)
                else:
                    self._bind_target(target, set(), env, scope)
            return
        self._scan_expr(stmt.value, env, scope)
        kinds = _classify_unittest_expr(stmt.value, env)
        for target in stmt.targets:
            self._bind_target(target, kinds, env, scope)

    def _handle_func_def(
        self,
        stmt: ast.FunctionDef | ast.AsyncFunctionDef,
        env: _UnitEnv,
        scope: _UnitScope,
    ) -> None:
        self._scan_decorators(stmt.decorator_list, env, scope)
        default_envs = self._scan_and_collect_defaults(stmt.args, env, scope)
        if not self.postponed_annotations:
            for arg in (
                *stmt.args.posonlyargs,
                *stmt.args.args,
                *stmt.args.kwonlyargs,
                *(a for a in (stmt.args.vararg, stmt.args.kwarg) if a is not None),
            ):
                if arg.annotation is not None:
                    self._scan_expr(arg.annotation, env, scope)
            if stmt.returns is not None:
                self._scan_expr(stmt.returns, env, scope)
        outer_non_class = scope.non_class_env if scope.scope_kind == "class" else env
        parent_owners = dict(scope.nonlocal_owners or {})
        param_names = _function_param_names(stmt.args)
        local_bound, _, global_names, nonlocal_names = _collect_scope_bindings(
            stmt.body
        )
        excluded = param_names | global_names | (local_bound - nonlocal_names)
        child_env: _UnitEnv = {
            k: set(v) for k, v in outer_non_class.items() if k not in excluded
        }
        for name in nonlocal_names:
            owner = parent_owners.get(name)
            if owner is not None and name in owner:
                child_env.setdefault(name, set()).update(owner[name])
        for name in global_names:
            if name in self.module_env:
                child_env.setdefault(name, set()).update(self.module_env[name])
        _update_unittest_env(child_env, default_envs)
        child_owners = dict(parent_owners)
        for name in (local_bound | param_names) - global_names - nonlocal_names:
            child_owners[name] = child_env
        child_scope = _UnitScope(
            scope_kind="function",
            non_class_env=child_env,
            global_names=frozenset(global_names),
            nonlocal_names=frozenset(nonlocal_names),
            enclosing_env=outer_non_class,
            nonlocal_owners=child_owners,
        )
        self._walk_scope(stmt.body, child_env, child_scope)
        self._bind_name(stmt.name, set(), env, scope)

    def _handle_class_def(
        self, stmt: ast.ClassDef, env: _UnitEnv, scope: _UnitScope
    ) -> None:
        self._scan_decorators(stmt.decorator_list, env, scope)
        for base in stmt.bases:
            self._scan_expr(base, env, scope)
        for kw in stmt.keywords:
            self._scan_expr(kw.value, env, scope)
        _, _, global_names, nonlocal_names = _collect_scope_bindings(stmt.body)
        outer_non_class = scope.non_class_env if scope.scope_kind == "class" else env
        parent_owners = dict(scope.nonlocal_owners or {})
        inherited_env: _UnitEnv = {
            k: set(v)
            for k, v in outer_non_class.items()
            if k not in global_names and k not in nonlocal_names
        }
        class_own_env: _UnitEnv = {}
        class_scope = _UnitScope(
            scope_kind="class",
            non_class_env=outer_non_class,
            global_names=frozenset(global_names),
            nonlocal_names=frozenset(nonlocal_names),
            enclosing_env=outer_non_class,
            nonlocal_owners=parent_owners,
            class_own_env=class_own_env,
            inherited_env=inherited_env,
        )
        self._walk_scope(
            stmt.body, class_own_env, class_scope, inherited_env=inherited_env
        )
        self._bind_name(stmt.name, set(), env, scope)

    def _delete_target(self, target: ast.AST, env: _UnitEnv, scope: _UnitScope) -> None:
        if isinstance(target, (ast.Tuple, ast.List)):
            for elt in target.elts:
                self._delete_target(elt, env, scope)
        elif isinstance(target, ast.Name):
            if (
                scope.class_own_env is not None
                and scope.inherited_env is not None
                and target.id not in scope.global_names
                and target.id not in scope.nonlocal_names
                and target.id in scope.inherited_env
            ):
                self._add_kinds(env, target.id, scope.inherited_env[target.id])
        else:
            self._scan_expr(target, env, scope)

    def _walk_branch(
        self, stmts: list[ast.stmt], env: _UnitEnv, scope: _UnitScope
    ) -> _UnitEnv:
        branch_env = _copy_unittest_env(env) if scope.class_own_env is not None else env
        for sub in stmts:
            self._walk_stmt(sub, branch_env, scope)
        return branch_env

    def _walk_if_stmt(self, stmt: ast.If, env: _UnitEnv, scope: _UnitScope) -> None:
        self._scan_expr(stmt.test, env, scope)
        body_env = self._walk_branch(stmt.body, env, scope)
        else_env = self._walk_branch(stmt.orelse, env, scope)
        if scope.class_own_env is not None:
            if stmt.orelse:
                for name in list(env):
                    if name not in body_env and name not in else_env:
                        env.pop(name, None)
            _update_unittest_env(env, body_env)
            _update_unittest_env(env, else_env)
            self._sync_class_env(env, scope)

    def _walk_for_stmt(
        self, stmt: ast.For | ast.AsyncFor, env: _UnitEnv, scope: _UnitScope
    ) -> None:
        self._scan_expr(stmt.iter, env, scope)
        body_env = _copy_unittest_env(env) if scope.class_own_env is not None else env
        self._bind_target(stmt.target, set(), body_env, scope)
        for sub in stmt.body:
            self._walk_stmt(sub, body_env, scope)
        else_env = self._walk_branch(stmt.orelse, env, scope)
        if scope.class_own_env is not None:
            _update_unittest_env(env, body_env)
            _update_unittest_env(env, else_env)
            self._sync_class_env(env, scope)

    def _walk_try_stmt(
        self,
        stmt: ast.Try | ast.TryStar,
        env: _UnitEnv,
        scope: _UnitScope,
    ) -> None:
        body_env = self._walk_branch(stmt.body, env, scope)
        no_shadow = replace(scope, can_shadow=False)
        handler_envs: list[_UnitEnv] = []
        for handler in stmt.handlers:
            if handler.type is not None:
                self._scan_expr(handler.type, env, no_shadow)
            h_env = _copy_unittest_env(env) if scope.class_own_env is not None else env
            if handler.name:
                self._bind_name(handler.name, set(), h_env, scope)
            for sub in handler.body:
                self._walk_stmt(sub, h_env, scope)
            handler_envs.append(h_env)
        orelse_env = self._walk_branch(stmt.orelse, body_env, scope)
        if scope.class_own_env is not None:
            _update_unittest_env(env, body_env)
            _update_unittest_env(env, orelse_env)
            for h_env in handler_envs:
                _update_unittest_env(env, h_env)
            self._sync_class_env(env, scope)
        for sub in stmt.finalbody:
            self._walk_stmt(sub, env, scope)

    def _walk_match_stmt(
        self, stmt: ast.Match, env: _UnitEnv, scope: _UnitScope
    ) -> None:
        self._scan_expr(stmt.subject, env, scope)
        no_shadow = replace(scope, can_shadow=False)
        case_envs: list[_UnitEnv] = []
        for case in stmt.cases:
            c_env = _copy_unittest_env(env) if scope.class_own_env is not None else env
            names: set[str] = set()
            _collect_pattern_names(case.pattern, names)
            for name in names:
                self._bind_name(name, set(), c_env, scope)
            if case.guard is not None:
                self._scan_expr(case.guard, c_env, no_shadow)
            for sub in case.body:
                self._walk_stmt(sub, c_env, scope)
            case_envs.append(c_env)
        if scope.class_own_env is not None:
            for c_env in case_envs:
                _update_unittest_env(env, c_env)
            self._sync_class_env(env, scope)

    def _walk_compound_stmt(
        self, stmt: ast.stmt, env: _UnitEnv, scope: _UnitScope
    ) -> None:
        if isinstance(stmt, ast.If):
            self._walk_if_stmt(stmt, env, scope)
        elif isinstance(stmt, ast.While):
            self._scan_expr(stmt.test, env, scope)
            body_env = self._walk_branch(stmt.body, env, scope)
            else_env = self._walk_branch(stmt.orelse, env, scope)
            if scope.class_own_env is not None:
                _update_unittest_env(env, body_env)
                _update_unittest_env(env, else_env)
                self._sync_class_env(env, scope)
        elif isinstance(stmt, (ast.For, ast.AsyncFor)):
            self._walk_for_stmt(stmt, env, scope)
        elif isinstance(stmt, (ast.With, ast.AsyncWith)):
            for item in stmt.items:
                self._scan_expr(item.context_expr, env, scope)
                if item.optional_vars is not None:
                    self._bind_target(item.optional_vars, set(), env, scope)
            for sub in stmt.body:
                self._walk_stmt(sub, env, scope)
        elif isinstance(stmt, (ast.Try, ast.TryStar)):
            self._walk_try_stmt(stmt, env, scope)
        elif isinstance(stmt, ast.Match):
            self._walk_match_stmt(stmt, env, scope)
        elif isinstance(stmt, ast.Assert):
            self._scan_expr(stmt.test, env, scope)
            if stmt.msg is not None:
                self._scan_expr(stmt.msg, env, replace(scope, can_shadow=False))
        else:
            for child in ast.iter_child_nodes(stmt):
                self._scan_expr(child, env, scope)

    def _walk_stmt(self, stmt: ast.stmt, env: _UnitEnv, scope: _UnitScope) -> None:
        if isinstance(stmt, ast.Import):
            self._handle_import(stmt, env, scope)
        elif isinstance(stmt, ast.ImportFrom):
            self._handle_import_from(stmt, env, scope)
        elif isinstance(stmt, ast.Assign):
            self._handle_assign(stmt, env, scope)
        elif isinstance(stmt, ast.Delete):
            for target in stmt.targets:
                self._delete_target(target, env, scope)
        elif isinstance(stmt, ast.AnnAssign):
            if stmt.value is not None:
                self._scan_expr(stmt.value, env, scope)
                self._bind_target(
                    stmt.target, _classify_unittest_expr(stmt.value, env), env, scope
                )
            elif not isinstance(stmt.target, ast.Name):
                self._scan_expr(stmt.target, env, scope)
            if (
                scope.scope_kind in {"module", "class"}
                and not self.postponed_annotations
            ):
                self._scan_expr(stmt.annotation, env, scope)
        elif isinstance(stmt, (ast.FunctionDef, ast.AsyncFunctionDef)):
            self._handle_func_def(stmt, env, scope)
        elif isinstance(stmt, ast.ClassDef):
            self._handle_class_def(stmt, env, scope)
        else:
            self._walk_compound_stmt(stmt, env, scope)


def _suppression_nodes(tree, parents):
    """Return each Python suppression once, in source order."""
    sites: list[ast.AST] = []
    seen: set[int] = set()

    def add(node: ast.AST) -> None:
        if id(node) not in seen:
            seen.add(id(node))
            sites.append(node)

    for node in ast.walk(tree):
        if isinstance(node, ast.Call):
            func = node.func
            is_xfail = (isinstance(func, ast.Attribute) and func.attr == "xfail") or (
                isinstance(func, ast.Name) and func.id == "xfail"
            )
        else:
            # Bare marks work in decorators, pytestmark containers and
            # pytest.param(marks=...). The function of a call is already
            # counted above, so never count it twice.
            parent = parents.get(node)
            is_call_func = isinstance(parent, ast.Call) and parent.func is node
            is_bare_pytest = (
                isinstance(node, ast.Attribute)
                and node.attr == "xfail"
                and isinstance(node.value, ast.Attribute)
                and node.value.attr == "mark"
                and isinstance(node.value.value, ast.Name)
                and node.value.value.id == "pytest"
            )
            is_xfail = is_bare_pytest and not is_call_func
        if is_xfail:
            add(node)
    for node in _UnittestExpectedFailureFinder(tree).collect():
        add(node)
    return sorted(sites, key=lambda node: (node.lineno, node.col_offset))


def _suppression_records(root):
    records = []
    option_sites = []
    for path in sorted({
        *(root / "test").rglob("*.py"),
        *(root / "benchmark").rglob("*.py"),
    }):
        name = path.relative_to(root).as_posix()
        tree = ast.parse(path.read_text(encoding="utf-8"), filename=name)
        parents = {
            child: node
            for node in ast.walk(tree)
            for child in ast.iter_child_nodes(node)
        }
        counts = Counter()
        for node in _suppression_nodes(tree, parents):
            scopes = []
            parent = parents.get(node)
            while parent is not None:
                if isinstance(
                    parent, (ast.FunctionDef, ast.AsyncFunctionDef, ast.ClassDef)
                ):
                    scopes.append(parent.name)
                parent = parents.get(parent)
            scope = ".".join(reversed(scopes)) or "<module>"
            counts[scope] += 1
            identifier = f"{name}::{scope}::{counts[scope]}"
            if name == OPTION_SWEEP and scope == "_sweep_params":
                option_sites.append(node)
            else:
                records.append(_record("X", identifier, name))
    if len(option_sites) != 1:
        raise ValueError(f"{OPTION_SWEEP}: expected one OPTION_VALUES_XFAIL consumer")
    for path in sorted((root / "src/suews_bridge").rglob("*.rs")):
        source = re.sub(
            r"//[^\n]*|/\*.*?\*/", "", path.read_text(encoding="utf-8"), flags=re.DOTALL
        )
        # Include cfg_attr(..., ignore) as well as unconditional attributes.
        for index, _match in enumerate(
            re.finditer(r"#\s*\[[^\]]*\bignore\b[^\]]*\]", source), 1
        ):
            name = path.relative_to(root).as_posix()
            records.append(_record("rust-ignore", f"{name}::{index}", name))
    return records


def extract_records(root: Path) -> tuple[list[dict], list[str]]:
    """Read every registered ledger and independently discover suppressions."""
    records, errors = [], []
    for extractor in (
        _json_records,
        _jacobian_records,
        _observer_records,
        _python_ledger_records,
        _suppression_records,
    ):
        try:
            records.extend(extractor(root))
        except (
            OSError,
            UnicodeError,
            ValueError,
            TypeError,
            KeyError,
            SyntaxError,
            yaml.YAMLError,
        ) as exc:
            errors.append(f"{extractor.__name__}: {exc}")
    counts = Counter((item["ledger"], item["id"]) for item in records)
    errors.extend(
        f"duplicate ledger entry: {key}" for key, count in counts.items() if count > 1
    )
    return sorted(records, key=lambda item: (item["ledger"], item["id"])), errors


def _matches(record, selector):
    return all(
        record["id"].startswith(value)
        if key == "id_prefix"
        else record.get(key) == value
        for key, value in selector.items()
    )


def _mapping_link(mapping, contracts):
    _container(mapping, dict, LINKS, "mappings item")
    allowed = {
        "ledger",
        "id",
        "id_prefix",
        "file",
        "function",
        "group",
        "category",
        "owner_issue",
    }
    if set(mapping) != {"selector", "contract", "issue", "classification"}:
        raise ValueError("expected selector, contract, issue and classification")
    selector = mapping["selector"]
    if not isinstance(selector, dict) or "ledger" not in selector:
        raise ValueError("selector needs a ledger")
    if set(selector) - allowed or not all(
        isinstance(v, str) and v for v in selector.values()
    ):
        raise ValueError("unsupported selector attributes")
    issue = _issue(mapping["issue"])
    contract = mapping["contract"]
    if contract not in contracts:
        raise ValueError(f"unknown contract id: {contract!r}")
    if mapping["classification"] not in CLASSES:
        raise ValueError("unknown classification")
    return {
        "contract": contract,
        "issue": issue,
        "classification": mapping["classification"],
    }


def link_records(
    records: list[dict], mappings: list[dict], contracts: set[str]
) -> tuple[list[dict], list[str]]:
    """Require one valid, live mapping per record, agreeing with native owners."""
    errors = []
    matched = [[] for _ in records]
    for index, mapping in enumerate(mappings):
        label = f"{LINKS}: mapping {index + 1}"
        try:
            link = _mapping_link(mapping, contracts)
        except (ValueError, TypeError, KeyError) as exc:
            errors.append(f"{label}: {exc}")
            continue
        selector = mapping["selector"]
        hits = [i for i, record in enumerate(records) if _matches(record, selector)]
        if not hits:
            errors.append(f"{label}: stale selector {selector}")
        for i in hits:
            matched[i].append(link)
    linked = []
    for record, matches in zip(records, matched, strict=True):
        label = f"{record['ledger']}:{record['id']}"
        if len(matches) != 1:
            errors.append(
                f"{label}: {'unmapped entry' if not matches else 'overlapping selectors'}"
            )
            continue
        link = matches[0]
        if "owner_issue" in record:
            try:
                if _issue(record["owner_issue"]) != link["issue"]:
                    errors.append(f"{label}: owner_issue disagrees with mapping")
            except ValueError as exc:
                errors.append(f"{label}: {exc}")
        linked.append({**record, **link})
    return linked, errors


def _load_links(root):
    contracts = set()
    name = "test/contracts.yml"
    registry = _container(_load(root, name)["contracts"], list, name, "contracts")
    for index, contract in enumerate(registry):
        _container(contract, dict, name, f"contracts/{index}")
        identifier = contract["id"]
        if not isinstance(identifier, str) or not re.fullmatch(
            r"C-[A-Z0-9-]+", identifier
        ):
            raise ValueError(f"invalid contract id: {identifier!r}")
        if identifier in contracts:
            raise ValueError(f"duplicate contract id: {identifier}")
        contracts.add(identifier)
    if not contracts:
        raise ValueError("empty contract registry")
    payload = _load(root, LINKS)
    mappings = _container(payload["mappings"], list, LINKS, "mappings")
    if type(payload["version"]) is not int or payload["version"] != 1:
        raise ValueError("unsupported link schema")
    return contracts, mappings


def check_tree(root: Path) -> dict:
    """Return the inventory, mappings, grouped counts and all diagnostics."""
    records, errors = extract_records(root)
    contracts, mappings = set(), []
    try:
        contracts, mappings = _load_links(root)
    except (
        OSError,
        UnicodeError,
        ValueError,
        TypeError,
        KeyError,
        yaml.YAMLError,
    ) as exc:
        errors.append(f"registry/links: {exc}")
    linked, link_errors = link_records(records, mappings, contracts)
    errors.extend(link_errors)
    counts = {key: dict.fromkeys(CLASSES, 0) for key in sorted(contracts)}
    groups = {}
    for record in linked:
        counts[record["contract"]][record["classification"]] += 1
        key = (
            record["contract"],
            record["issue"],
            record["ledger"],
            record["classification"],
        )
        group = groups.setdefault(key, {"records": 0, "occurrences": 0, "slices": 0})
        group["records"] += 1
        group["occurrences"] += record.get("occurrences", 0)
        group["slices"] += record.get("slices", 0)
    active_issues = sorted({
        item["issue"] for item in linked if item["classification"] in ACTIVE_CLASSES
    })
    active_issue_set = set(active_issues)
    rationale_issues = sorted({
        item["issue"]
        for item in linked
        if item["classification"] in RATIONALE_CLASSES
        and item["issue"] not in active_issue_set
    })
    return {
        "summary": {
            "records": len(records),
            "mapped": len(linked),
            "errors": len(errors),
            **{kind: sum(c[kind] for c in counts.values()) for kind in CLASSES},
        },
        "contracts": counts,
        "groups": [
            {
                "contract": key[0],
                "issue": key[1],
                "ledger": key[2],
                "classification": key[3],
                **value,
            }
            for key, value in sorted(groups.items())
        ],
        "issues": sorted({*active_issues, *rationale_issues}),
        "active_issues": active_issues,
        "rationale_issues": rationale_issues,
        "records": linked,
        "errors": errors,
    }


def render_report(report: dict) -> str:
    """Render ASCII Markdown; a green inventory is not scientific validation."""
    summary = report["summary"]
    status = "FAILED" if report["errors"] else "green"
    active_issues = report.get("active_issues", ())
    rationale_issues = report.get("rationale_issues", ())
    lines = [
        "# Recorded test debt",
        "",
        f"Inventory {status} with {summary['defect']} recorded defects; "
        f"{summary['coverage_gap']} coverage gaps; {summary['accepted_exception']} accepted exceptions.",
        f"{summary['mapped']}/{summary['records']} records mapped; {summary['errors']} errors.",
        f"Owners: {len(active_issues)} active (must stay open); "
        f"{len(rationale_issues)} rationale-only (may be closed).",
        "",
        "Counts are stored records, not unique bugs or evidence that physics passes.",
        "Occurrence weights apply only to optional-read/literal counters; slices only to mutation records.",
        "",
        "| Contract | Defects | Coverage gaps | Accepted exceptions |",
        "| --- | ---: | ---: | ---: |",
    ]
    for contract, counts in report["contracts"].items():
        lines.append(
            f"| {contract} | {counts['defect']} | {counts['coverage_gap']} | {counts['accepted_exception']} |"
        )
    lines += [
        "",
        "## Ledger and owner breakdown",
        "",
        "| Contract | Issue | Ledger | Classification | Records | Occurrences | Slices |",
        "| --- | --- | --- | --- | ---: | ---: | ---: |",
    ]
    for group in report["groups"]:
        lines.append(
            "| {contract} | #{issue} | {ledger} | {classification} | {records} | {occurrences} | {slices} |".format(
                **group
            )
        )
    lines += ["", "## Errors", ""]
    lines.extend(f"- {error}" for error in report["errors"])
    if not report["errors"]:
        lines.append("None.")
    return "\n".join(lines).encode("ascii", errors="backslashreplace").decode("ascii")


def main(argv: list[str] | None = None) -> int:
    """Print Markdown, optionally persist JSON, and fail findings in strict mode."""
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument(
        "--root", type=Path, default=Path(__file__).resolve().parents[2]
    )
    mode = parser.add_mutually_exclusive_group()
    mode.add_argument("--report", action="store_true", help="report only (default)")
    mode.add_argument(
        "--strict", action="store_true", help="fail on inventory/link errors"
    )
    parser.add_argument(
        "--json", type=Path, help="also write a machine-readable report"
    )
    args = parser.parse_args(argv)
    report = check_tree(args.root)
    print(render_report(report))
    if args.json:
        args.json.write_text(json.dumps(report, indent=2) + "\n", encoding="utf-8")
    return int(args.strict and bool(report["errors"]))


if __name__ == "__main__":
    raise SystemExit(main())
