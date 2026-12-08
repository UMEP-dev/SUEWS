"""Harvest every YAML field spelling from the repository's history (#2690).

Reads three sources and writes one JSON file that the field-name ledger is
checked against (``test/unit/test_field_names.py``):

1. Rename tables, through git history. Every commit that touched a rename
   table module is parsed; each string-to-string mapping (a dict entry or a
   pair of strings) is recorded with the commit and schema version that first
   carried it, and whether today's tree still has it. Keys the converter
   pops as code (``props.pop("soil_observation")``) are recorded the same way.
2. Schema history. The data-model classes are parsed at each formal release
   tag (including 2026.6.5, cut from a release branch after the 2026.5 dev
   cycle) and at the last commit of every schema version from ``2026.5.dev1``;
   each field that appears or disappears in a class between two consecutive
   points is recorded with the version that changed it.
3. Sample spellings. The release fixtures and the sample configuration at the
   last commit of each schema version are walked key by key; each key that
   appears or disappears is recorded the same way.

Needs full git history (``git fetch --unshallow``) and PyYAML. Run from the
repository root::

    python scripts/data_model/harvest_field_names.py --revision REV > test/fixtures/field_names/harvest.json

Everything is read from the history up to ``REV`` (default ``HEAD``), never
from the working tree, and the file records it as ``revision``: the last
point of the schema history is the newest commit there that touched the
data model, so the same ``REV`` reproduces the file byte for byte and a
later one moves that point.
"""

import argparse
import ast
from itertools import pairwise
import json
import re
import subprocess
import sys

import yaml

TABLE_MODULES = (
    "src/supy/data_model/core/field_renames.py",
    "src/supy/data_model/core/physics_families.py",
    "src/supy/data_model/core/df_column_renames.py",
    "src/supy/data_model/validation/pipeline/phase_a.py",
    "src/supy/util/converter/yaml_upgrade.py",
)
CODE_MOVES = ("src/supy/util/converter/yaml_upgrade.py",)
VERSION_MODULES = (
    "src/supy/data_model/configuration/version.py",
    "src/supy/data_model/schema/version.py",
)
MODEL_DIR = "src/supy/data_model/core/"
SAMPLE = "src/supy/sample_data/sample_config.yml"
RELEASES = (
    ("2025.10.15", "2025.12"),
    ("2025.11.20", "2025.12"),
    ("2026.1.28", "2026.1"),
    ("2026.4.3", "2026.4"),
)
# The 2026.5.devN cycle was collapsed into 2026.5 when 2026.6.5 shipped it.
COLLAPSED = {"2026.5.dev": "2026.5"}
# Releases cut from a release branch after their dev cycle was collapsed: the
# tag is read as its own point, after the cycle's last dev point and before
# master's last commit under the collapsed label (which can hold later work).
CYCLE_RELEASES = (("2026.6.5", "2026.5"),)
_WRAPPER = frozenset({"value", "ref", "desc", "DOI", "ID"})


def _git(*args: str) -> str:
    """Run git and return its output; a failing command stops the harvest."""
    return subprocess.run(
        ["git", *args], capture_output=True, text=True, check=True
    ).stdout


def _show(sha: str, path: str) -> str:
    """Return *path* as it stood at *sha*, or ``""`` when it did not exist then.

    A missing commit is an error, not an absent file: the commit is checked
    first, so a shallow clone or a mistyped sha cannot read as "no file".
    """
    _git("cat-file", "-e", f"{sha}^{{commit}}")
    absent = subprocess.run(
        ["git", "cat-file", "-e", f"{sha}:{path}"], capture_output=True, check=False
    ).returncode
    return "" if absent else _git("show", f"{sha}:{path}")


def _history(path: str, revision: str) -> list[tuple[str, str]]:
    """Return (sha, path at that commit) for *path* up to *revision*, oldest first."""
    rows: list[list[str]] = []
    for line in _git(
        "log", "--follow", "--name-only", "--format=@@%H", revision, "--", path
    ).splitlines():
        if line.startswith("@@"):
            rows.append([line[2:], ""])
        elif line.strip() and rows and not rows[-1][1]:
            rows[-1][1] = line.strip()
    return [(sha, where) for sha, where in reversed(rows)]


_VERSIONS: dict[str, str | None] = {}


def version_at(sha: str) -> str | None:
    """Return ``CURRENT_SCHEMA_VERSION`` as it stood at *sha*."""
    if sha not in _VERSIONS:
        _VERSIONS[sha] = None
        for path in VERSION_MODULES:
            source = _show(sha, path)
            for node in ast.parse(source).body if source else ():
                target = (
                    getattr(node, "target", None)
                    or (getattr(node, "targets", None) or [None])[0]
                )
                if getattr(target, "id", "") == "CURRENT_SCHEMA_VERSION":
                    _VERSIONS[sha] = node.value.value
            if _VERSIONS[sha]:
                break
    return _VERSIONS[sha]


def _text(node: ast.AST | None) -> str | None:
    if isinstance(node, ast.Constant) and isinstance(node.value, str):
        return node.value
    return None


def _table_name(scope: str, node: ast.AST) -> str:
    target = node.targets[0] if isinstance(node, ast.Assign) else node.target
    name = getattr(target, "id", None) or getattr(target, "attr", "<expr>")
    return f"{scope}.{name}" if scope else name


def _mappings(value: ast.AST, table: str, found: set) -> None:
    for node in ast.walk(value):
        if isinstance(node, ast.Dict):
            for key, item in zip(node.keys, node.values):
                old, new = _text(key), _text(item)
                if old and new:
                    found.add((table, old, new))
        elif isinstance(node, (ast.Tuple, ast.List)) and len(node.elts) == 2:
            old, new = _text(node.elts[0]), _text(node.elts[1])
            if old and new:
                found.add((table, old, new))


def table_pairs(source: str, module: str) -> set[tuple[str, str, str]]:
    """Return every (table, old, new) string mapping written in *source*."""
    found: set[tuple[str, str, str]] = set()

    def visit(node: ast.AST, scope: str) -> None:
        for child in ast.iter_child_nodes(node):
            if isinstance(child, (ast.FunctionDef, ast.AsyncFunctionDef, ast.ClassDef)):
                visit(child, f"{scope}.{child.name}" if scope else child.name)
            elif isinstance(child, (ast.Assign, ast.AnnAssign)):
                if child.value is not None:
                    _mappings(
                        child.value, f"{module}:{_table_name(scope, child)}", found
                    )
            else:
                if isinstance(child, ast.Dict):
                    _mappings(child, f"{module}:{scope or '<module>'}.<inline>", found)
                visit(child, scope)

    visit(ast.parse(source, filename=module), "")
    return found


def code_moves(source: str) -> set[str]:
    """Return the keys a converter pops by literal name (``x.pop("key")``)."""
    found = set()
    tree = ast.parse(source)
    for node in ast.walk(tree):
        if (
            isinstance(node, ast.Call)
            and isinstance(node.func, ast.Attribute)
            and node.func.attr == "pop"
            and node.args
            and (key := _text(node.args[0]))
        ):
            found.add(key)
    return found


def _first_seen(paths, extract, revision) -> dict:
    seen: dict = {}
    current: set = set()
    for path in paths:
        for sha, where in _history(path, revision):
            try:
                now = extract(_show(sha, where) if where else "", where)
            except SyntaxError as error:
                sys.exit(f"cannot parse {where} at {sha[:9]}: {error}")
            for item in now - current:
                seen.setdefault(item, {"sha": sha[:9], "version": version_at(sha)})
            current = now
        for item in current:
            seen[item]["at_head"] = True
        current = set()
    return seen


def _model_fields(sha: str) -> dict:
    """Return :func:`model_fields` for the data-model modules at *sha*."""
    paths = [
        p
        for p in _git("ls-tree", "-r", "--name-only", sha, MODEL_DIR).split()
        if p.endswith(".py")
    ]
    try:
        return model_fields({path: _git("show", f"{sha}:{path}") for path in paths})
    except SyntaxError as error:
        sys.exit(f"cannot parse {error.filename} at {sha[:9]}: {error}")


def _class_fields(node: ast.ClassDef) -> tuple[list[str], dict[str, set[str]]]:
    """Return a class body's YAML field names and the names each annotation uses."""
    names: list[str] = []
    refs: dict[str, set[str]] = {}
    for stmt in node.body:
        if not (isinstance(stmt, ast.AnnAssign) and isinstance(stmt.target, ast.Name)):
            continue
        if stmt.target.id.startswith("_") or "ClassVar" in ast.unparse(stmt.annotation):
            continue
        alias = None
        if isinstance(stmt.value, ast.Call):
            for keyword in stmt.value.keywords:
                if keyword.arg in {"alias", "validation_alias"}:
                    alias = _text(keyword.value) or alias
        name = alias or stmt.target.id
        names.append(name)
        refs[name] = {
            n.id for n in ast.walk(stmt.annotation) if isinstance(n, ast.Name)
        }
    return names, refs


def _pydantic(bases: dict[str, list[str]]) -> set[str]:
    """Return the classes that derive, by name, from a Pydantic base."""
    models = {"BaseModel", "RootModel"}
    grew = True
    while grew:
        grew = False
        for name, names in bases.items():
            if name not in models and models.intersection(names):
                models.add(name)
                grew = True
    return models


def _ancestors(
    name: str, bases: dict, own: dict, seen: tuple[str, ...] = ()
) -> tuple[str, ...]:
    found: list[str] = []
    for base in bases.get(name, ()):
        if base in own and base not in seen and base not in found:
            found.append(base)
            found.extend(
                a for a in _ancestors(base, bases, own, (*seen, name)) if a not in found
            )
    return tuple(found)


def model_fields(sources: dict[str, str]) -> dict:
    """Return {class: (names, ancestors, {held class: field}, {name: declaring class}, {name: shape})}.

    *sources* maps a path to the text of a data-model module. A class's names
    include those it inherits from data-model bases, so a field that moves up
    to a base class is not reported as a change.
    """
    own: dict[str, list[str]] = {}
    bases: dict[str, list[str]] = {}
    refs: dict[str, dict[str, set[str]]] = {}
    for path, source in sources.items():
        tree = ast.parse(source, filename=path)
        for node in tree.body:
            if isinstance(node, ast.ClassDef):
                own[node.name], refs[node.name] = _class_fields(node)
                bases[node.name] = [
                    ast.unparse(b).rsplit(".", 1)[-1] for b in node.bases
                ]
    models = _pydantic(bases)
    classes = {}
    for name in sorted(models & set(own)):
        chain = _ancestors(name, bases, own)
        declared = {
            field: owner for owner in (*reversed(chain), name) for field in own[owner]
        }
        if not declared:
            continue
        held: dict[str, str] = {}
        for owner in (name, *chain):
            for field, used in refs[owner].items():
                for cls in sorted(used & models):
                    held.setdefault(cls, field)
        shapes = {
            field: value_shape(refs[declared[field]][field], models)
            for field in declared
        }
        classes[name] = (frozenset(declared), chain, held, declared, shapes)
    return classes


# Names in an annotation that say nothing about the value's shape.
_TYPING = frozenset({"Optional", "Union", "Annotated", "Field", "None", "Any"})
# Containers, by the shape they give the value.
_MAPPINGS = frozenset({"Dict", "dict", "Mapping"})
_LISTS = frozenset({"List", "list", "Sequence", "Tuple", "tuple"})
# The model class that wraps one value (``{value: x, ref: ...}``): a scalar.
_VALUE_WRAPPERS = frozenset({"RefValue"})


def value_shape(used: set[str], models: set[str]) -> str:
    """Return the shapes a field's annotation admits, as ``mapping+scalar`` and so on.

    *used* is the set of names the annotation uses. A Pydantic class other
    than a value wrapper, or a dict type, admits a mapping; a list type
    admits a list; any other name (``float``, an enum, ``FlexibleRefValue``,
    ``Literal``) admits a scalar. A rename that keeps the key but not the
    shape needs code that moves the value, so the ledger test compares these.
    """
    kinds = set()
    for name in used - _TYPING:
        if name in _MAPPINGS or (name in models and name not in _VALUE_WRAPPERS):
            kinds.add("mapping")
        elif name in _LISTS:
            kinds.add("list")
        else:
            kinds.add("scalar")
    return "+".join(sorted(kinds))


def _sample_paths(text: str) -> set[str]:
    def walk(doc, prefix: str) -> set[str]:
        out: set[str] = set()
        if isinstance(doc, dict):
            if "value" in doc and set(doc) <= _WRAPPER:
                return out
            for key, item in doc.items():
                path = f"{prefix}.{key}" if prefix else str(key)
                out.add(path)
                out |= walk(item, path)
        elif isinstance(doc, list):
            for item in doc:
                out |= walk(item, f"{prefix}[]")
        return out

    return walk(yaml.safe_load(text), "") if text else set()


def _points(revision: str) -> list[tuple[str, str, str]]:
    """Return (label, schema version, sha): release tags, then each version's last commit."""
    points = [(tag, at, _git("rev-list", "-n1", tag).strip()) for tag, at in RELEASES]
    last: dict[str, str] = {}
    log = _git(
        "log",
        "--first-parent",
        "--format=%H",
        revision,
        "--",
        *VERSION_MODULES,
        SAMPLE,
        MODEL_DIR,
    )
    for sha in log.split():  # newest first
        version = version_at(sha)
        if version and version not in last:
            last[version] = sha
    # Every dev label, and every label a dev cycle was collapsed into.
    tail = [v for v in last if ".dev" in v or v in COLLAPSED.values()]

    tail.sort(
        key=lambda v: (
            v.split(".dev")[0],
            0 if ".dev" in v else 1,
            int(v.split(".dev")[1]) if ".dev" in v else 0,
        )
    )
    for version in tail:
        at = version
        for prefix, label in COLLAPSED.items():
            if version.startswith(prefix):
                at = label
        points.append((version, at, last[version]))
    for tag, at in CYCLE_RELEASES:
        point = (tag, at, _git("rev-list", "-n1", tag).strip())
        labels = [label for label, _, _ in points]
        if at in labels:
            points.insert(labels.index(at), point)
        else:
            cycle = [i for i, (_, a, _) in enumerate(points) if a == at]
            points.insert(cycle[-1] + 1 if cycle else len(points), point)
    return points


def _changes(points, read, top=None) -> list[list[str]]:
    rows = []
    before = None
    for label, at, sha in points:
        now = read(sha)
        if before is not None:
            for change, items, other in (
                ("gone", before - now, now),
                ("new", now - before, before),
            ):
                kept = (
                    items
                    if top is None
                    else {item for item in items if top(item, other)}
                )
                rows.extend([at, label, change, *item] for item in sorted(kept))
        before = now
    return rows


def _with_chains(rows, points, chains) -> list[list[str]]:
    """Append each changed class's data-model ancestors, as at that point."""
    sha_of = {label: sha for label, _, sha in points}
    before = {b[0]: a[2] for a, b in pairwise(points)}
    out = []
    for at, label, change, cls, name in rows:
        sha = sha_of[label] if change == "new" else before[label]
        out.append([
            at,
            label,
            change,
            cls,
            name,
            chains.get((sha, cls), ""),
            chains[sha, cls, name],
        ])
    return out


def _outermost(item: tuple[str], other: set) -> bool:
    """Keep a sample key only where its parent exists on both sides."""
    parent = item[0].rpartition(".")[0]
    return not parent or (parent,) in other


def _deduplicated(series: list[tuple[str, dict]]) -> dict:
    """Store a point's classes only where they differ from the point before.

    A point equal to its predecessor holds the predecessor's label instead;
    :func:`classes_at` resolves it.
    """
    out: dict = {}
    previous = None
    for label, value in series:
        out[label] = value if previous is None or value != previous[1] else previous[0]
        if out[label] is value:
            previous = (label, value)
    return out


def classes_at(harvest: dict, label: str) -> dict:
    """Return the data-model classes at one point of a harvest."""
    value = harvest["classes"][label]
    return harvest["classes"][value] if isinstance(value, str) else value


def _dumps(out: dict) -> str:
    """Write one key per line and one row per line, so diffs stay readable."""
    lines = ["{"]
    keys = sorted(out)
    for i, key in enumerate(keys):
        value = out[key]
        end = "," if i < len(keys) - 1 else ""
        if isinstance(value, list):
            rows = [json.dumps(row) for row in value]
            lines.append(f"{json.dumps(key)}: [")
            lines.extend(f"  {row}," for row in rows[:-1])
            lines.extend(f"  {row}" for row in rows[-1:])
            lines.append(f"]{end}")
        elif isinstance(value, dict):
            items = sorted(value.items())
            lines.append(f"{json.dumps(key)}: {{")
            lines.extend(
                f"  {json.dumps(k)}: {json.dumps(v, sort_keys=True)}{',' if j < len(items) - 1 else ''}"
                for j, (k, v) in enumerate(items)
            )
            lines.append(f"}}{end}")
        else:
            lines.append(f"{json.dumps(key)}: {json.dumps(value)}{end}")
    lines.append("}")
    return "\n".join(lines) + "\n"


def main(argv: list[str] | None = None) -> None:
    """Write the harvest of the history up to ``--revision`` to standard output."""
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument(
        "--revision",
        default="HEAD",
        help="commit whose history is read (default HEAD); recorded in the file",
    )
    revision = parser.parse_args(argv).revision
    pairs = _first_seen(
        TABLE_MODULES,
        lambda src, where: table_pairs(
            src, where.rsplit("/", 1)[-1].removesuffix(".py")
        ),
        revision,
    )
    moves = _first_seen(CODE_MOVES, lambda src, where: code_moves(src), revision)
    points = _points(revision)
    label_of = {sha: label for label, _, sha in points}

    chains: dict[tuple[str, str], str] = {}
    classes: dict[str, dict[str, list]] = {}
    shapes: dict[str, list[list[str]]] = {}
    first: dict[str, list[str]] = {}
    last: dict[str, list[str]] = {}

    def schema(sha: str) -> set[tuple[str, str]]:
        found = set()
        fields = _model_fields(sha)
        if not classes:
            first.update({cls: sorted(names) for cls, (names, *_) in fields.items()})
        last.clear()
        last.update({cls: sorted(names) for cls, (names, *_) in fields.items()})
        classes[sha[:9]] = {
            cls: ["|".join(chain), held]
            for cls, (_, chain, held, _, _) in sorted(fields.items())
        }
        label = label_of[sha]
        for cls, (names, chain, _, declared, shape) in fields.items():
            for name in names:
                found.add((cls, name))
                chains[sha, cls] = "|".join(chain)
                chains[sha, cls, name] = declared[name]
                series = shapes.setdefault(f"{cls}.{name}", [])
                if not series or series[-1][1] != shape[name]:
                    series.append([label, shape[name]])
        return found

    def sample(sha: str) -> set[tuple[str]]:
        return {(path,) for path in _sample_paths(_git("show", f"{sha}:{SAMPLE}"))}

    out = {
        "revision": _git("rev-parse", revision).strip(),
        "points": [[label, at, sha[:9]] for label, at, sha in points],
        "table_pairs": sorted(
            [*key, rec["sha"], rec["version"], rec.get("at_head", False)]
            for key, rec in pairs.items()
        ),
        "code_moves": sorted(
            [key, rec["sha"], rec["version"], rec.get("at_head", False)]
            for key, rec in moves.items()
        ),
        "schema_changes": _with_chains(_changes(points, schema), points, chains),
        "sample_changes": _changes(points, sample, _outermost),
        "classes": _deduplicated([
            (label, classes[sha[:9]]) for label, _, sha in points
        ]),
        "first_fields": first,
        "last_fields": last,
        "shapes": shapes,
    }
    sys.stdout.write(_dumps(out))


if __name__ == "__main__":
    main()


# -- proposing events from a harvest ------------------------------------------------


_PATH = re.compile(r"[a-z_][a-z0-9_]*(\.[a-z_][a-z0-9_]*)+")


def _all_in(base: str, known: dict, by_class: dict) -> bool:
    """Return whether every subclass of *base* changed too."""
    return all(
        k in by_class for k, (chain, _) in known.items() if base in chain.split("|")
    )


def _linked(table: dict[str, set[str]], old: str, new: str, hops: int = 3) -> bool:
    """Return whether the rename tables lead from *old* to *new* in a few hops."""
    frontier = {old}
    for _ in range(hops):
        frontier = {
            target for spelling in frontier for target in table.get(spelling, ())
        }
        if new in frontier:
            return True
    return False


def _continuations(harvest: dict) -> dict[str, dict[str, str]]:
    """Return, per point, the classes that vanished and the class that took over.

    A class that disappears while a new class appears with at least two of its
    field names is the same YAML block under a new class name.
    """
    out: dict[str, dict[str, str]] = {}
    labels = [label for label, _, _ in harvest["points"]]
    for before, label in pairwise(labels):
        gone_classes = set(classes_at(harvest, before)) - set(
            classes_at(harvest, label)
        )
        new_classes = set(classes_at(harvest, label)) - set(classes_at(harvest, before))
        names: dict[tuple[str, str], set[str]] = {}
        for _, where, change, cls, name, *_ in harvest["schema_changes"]:
            if where == label and (cls in gone_classes or cls in new_classes):
                names.setdefault((change, cls), set()).add(name)
        moves = {}
        for old in gone_classes:
            shared = {
                new: len(
                    names.get(("gone", old), set()) & names.get(("new", new), set())
                )
                for new in new_classes
            }
            best = max(shared, key=shared.get, default=None)
            if best and shared[best] >= 2:
                moves[old] = best
        out[label] = moves
    return out


class _Step:
    """The field changes between one point of the schema history and the next."""

    def __init__(
        self, harvest: dict, points: tuple[str, str], changes: dict, carried: dict
    ) -> None:
        self.before = classes_at(harvest, points[0])
        self.after = classes_at(harvest, points[1])
        self.changes = changes
        self.carried = carried
        whole_gone = set(self.before) - set(self.after)
        self.gone = [
            (self.carried.get(c, c), name)
            for name, by_class in changes["gone"].items()
            for c in self._tops(by_class, self.before)
            if c not in whole_gone or c in self.carried
        ]
        self.new = [
            (c, name)
            for name, by_class in changes["new"].items()
            for c in self._tops(by_class, self.after)
        ]
        same = set(self.gone) & set(self.new)
        self.gone = [item for item in self.gone if item not in same]
        self.new = [item for item in self.new if item not in same]

    @staticmethod
    def _tops(by_class: dict[str, list[str]], known: dict) -> list[str]:
        """Attribute a change to a base class only if every subclass shares it."""
        keep = []
        for c in sorted(by_class):
            if any(a in by_class and _all_in(a, known, by_class) for a in by_class[c]):
                continue
            if not _all_in(c, known, by_class):
                continue
            keep.append(c)
        return keep

    def related(self, cls: str, other: str, old: str, name: str) -> bool:
        """Return whether *other* is *cls* or one of its bases or subclasses."""
        mine = {cls, *self.changes["gone"].get(old, {}).get(cls, [])}
        theirs = {other, *self.changes["new"].get(name, {}).get(other, [])}
        return other in mine or cls in theirs


def _pair(step: _Step, table: dict[str, set[str]], cls: str, old: str, paired: set):
    """Return (kind, target) for a field *old* that left *cls* at *step*."""
    match = [
        (c, name)
        for c, name in step.new
        if (c, name) not in paired
        and step.related(cls, c, old, name)
        and _linked(table, old, name)
    ]
    if len(match) == 1:
        paired.add(match[0])
        return "rename", match[0][1]
    held = step.after.get(cls, ["", {}])[1]
    moved = [
        (c, name)
        for c, name in step.new
        if c in held and c != cls and (name == old or _linked(table, old, name))
    ]
    if len(moved) == 1:
        paired.add(moved[0])
        return "fold", f"{held[moved[0][0]]}.{moved[0][1]}"
    folds = sorted(target for target in table.get(old, ()) if _PATH.fullmatch(target))
    if folds:
        return "fold", folds[0]
    return "retire", ""


def propose(harvest: dict) -> list[dict[str, str]]:
    """Propose ledger events from a harvest, in lineage order.

    Between two consecutive points of the schema history, a field that leaves a
    class and a field that joins it are paired as a rename when the rename
    tables (at any time) lead from one spelling to the other; a field that
    leaves for a block its class holds is a fold into that block, as is a field
    with a table entry to a dotted path; a field left over is a retire, or an
    add when it joined. Fields of a class that vanishes whole are not proposed
    (the field that held the block is), unless another class carries the block
    on under a new name; fields a new class inherits from an older base are
    not added again. Owners are the class names of the last point.
    """
    table: dict[str, set[str]] = {}
    for _, old, new, *_ in harvest["table_pairs"]:
        table.setdefault(old, set()).add(new)
    moves = _continuations(harvest)
    labels = [label for label, _, _ in harvest["points"]]
    at_of = {label: at for label, at, _ in harvest["points"]}

    def today(cls: str, label: str) -> str:
        for later in labels[labels.index(label) + 1 :]:
            cls = moves[later].get(cls, cls)
        return cls

    rows: dict[str, dict[str, dict[str, dict[str, list[str]]]]] = {}
    declared: dict[tuple[str, str, str], str] = {}
    for _, label, change, cls, name, chain, owner in harvest["schema_changes"]:
        by_name = rows.setdefault(label, {"gone": {}, "new": {}})[change]
        by_name.setdefault(name, {})[cls] = chain.split("|") if chain else []
        declared[label, cls, name] = owner
    events = []
    for before, label in pairwise(labels):
        changes = rows.get(label, {"gone": {}, "new": {}})
        step = _Step(harvest, (before, label), changes, moves[label])
        paired: set[tuple[str, str]] = set()
        for cls, old in step.gone:
            kind, target = _pair(step, table, cls, old, paired)
            events.append([today(cls, label), at_of[label], kind, old, target, label])
        for cls, name in step.new:
            inherited = declared[label, cls, name]
            if inherited != cls and inherited in step.before:
                continue  # arrives with a base class that already had it
            if (cls, name) not in paired:
                events.append([today(cls, label), at_of[label], "add", "", name, label])
    keys = ("owner", "at", "kind", "old", "new", "point")
    return [dict(zip(keys, event, strict=True)) for event in events]
