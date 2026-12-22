#!/usr/bin/env python3
"""Require a CURRENT_SCHEMA_VERSION bump when the YAML configuration schema changes.

Usage
-----
    python scripts/lint/check_schema_version_bump.py [--base BASE_REF]

Compares the working tree with its merge base with `BASE_REF` (default
`origin/master`) and enforces two rules:

1. Schema bump. `export_yaml_schema.py` writes down the configuration schema of
   both trees. When they differ in a field, type, option, default, unit or
   limit, `CURRENT_SCHEMA_VERSION` must have a new value. Text for readers and
   the declarations of when a field is read or required are not part of the
   comparison. Rewording a description and renaming or moving a class therefore
   need no bump.
2. Documentation sync. When `CURRENT_SCHEMA_VERSION` has a new value, at
   least one of `dev-ref/schema/schema_versioning.rst` and
   `docs/source/inputs/transition_guide.rst` must have changed as well. The
   schemas are not compared then.

Both rules follow gh#1304: schema changes went out in several releases
without a bump, and the migration notes for users fell behind.

A change in how an unchanged schema is read or run, for example in a
validator, does not show here. It stays with the reviewer; see
`.claude/rules/python/schema-versioning.md`, which also says when a changed
schema needs no bump.

Bypassing
---------
When a schema change needs no bump, a maintainer can add the label
`0-ci:schema-audit-ok` to the pull request.
`.github/workflows/schema-version-audit.yml` then skips this script, so the
label waives both rules.

Exit codes
----------
* 0 -- nothing is missing.
* 1 -- a schema bump or a documentation change is missing.
* 2 -- the trees could not be compared.
"""

from __future__ import annotations

import argparse
import difflib
import json
import os
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile

from version_audit import (
    extract_literal_assignments,
    read_file_at_ref,
    resolve_merge_base,
    run_git,
)

_SOURCE_DIR = "src/supy"
_VERSION_FILE = "src/supy/data_model/configuration/version.py"
_DOCS = (
    "dev-ref/schema/schema_versioning.rst",
    "docs/source/inputs/transition_guide.rst",
)
_EXPORTER = Path(__file__).resolve().with_name("export_yaml_schema.py")

# A longer line, such as the default of an hourly profile, is cut in the report.
_WIDTH = 300


def _differences(old: dict[str, list[str]], new: dict[str, list[str]]) -> str:
    """Return a report of what `old` and `new` say differently.

    Paths with the same change share one entry.
    """
    paths: dict[tuple[str, ...], list[str]] = {}
    for path in sorted(old.keys() | new.keys()):
        before, after = old.get(path, []), new.get(path, [])
        parent = path.rpartition(".")[0]
        # A field that comes or goes takes its subfields with it.
        if before == after or (parent in old) != (parent in new):
            continue
        change = tuple(d for d in difflib.ndiff(before, after) if d[0] in "-+")
        paths.setdefault(change, []).append(path or "(top level)")
    report = []
    for change, (first, *more) in paths.items():
        report.append(f"{first} and {len(more)} more" if more else first)
        report += [
            f"  {line[:_WIDTH]} ..." if len(line) > _WIDTH else f"  {line}"
            for line in change
        ]
    return "\n".join(report)


def _export(tree: Path) -> dict[str, list[str]]:
    """Return the configuration schema that the SuPy source in `tree` defines."""
    with tempfile.TemporaryDirectory() as tmp:
        output = Path(tmp, "schema.json")
        # -B leaves no bytecode, which would hide another edit in the same second.
        subprocess.run(
            [sys.executable, "-B", str(_EXPORTER), str(tree), str(output)],
            check=True,
            capture_output=True,
            text=True,
        )
        return json.loads(output.read_text(encoding="utf-8"))


def _export_at(ref: str) -> dict[str, list[str]]:
    """Return what `_export` gives for the source at `ref`."""
    with tempfile.TemporaryDirectory(prefix=f"base-{ref[:9]}-") as tmp:
        archive = str(Path(tmp, "source.tar"))
        run_git(["archive", "--output", archive, ref, _SOURCE_DIR])
        shutil.unpack_archive(archive, tmp, filter="data")
        return _export(Path(tmp))


def _schema_version(source: str) -> object:
    """Return the literal assigned to `CURRENT_SCHEMA_VERSION` in `source`."""
    name = "CURRENT_SCHEMA_VERSION"
    return extract_literal_assignments(source, (name,))[name]


def _audit(base: str) -> str:
    """Return what the working tree lacks compared with `base`, or an empty string."""
    old = _schema_version(read_file_at_ref(base, _VERSION_FILE) or "")
    new = _schema_version(Path(_VERSION_FILE).read_text(encoding="utf-8"))
    changed = run_git(["diff", "--name-only", "--no-renames", base]).splitlines()

    if new != old:
        if set(_DOCS) & set(changed):
            return ""
        return (
            f"CURRENT_SCHEMA_VERSION moved from {old!r} to {new!r}, and neither "
            f"{_DOCS[0]} nor {_DOCS[1]} changed. Users find the upgrade path "
            "there: describe the change in at least one of them."
        )

    if not any(path.startswith(f"{_SOURCE_DIR}/") for path in changed):
        return ""
    differences = _differences(_export_at(base), _export(Path.cwd()))
    if not differences:
        return ""
    return (
        f"The configuration schema changed and CURRENT_SCHEMA_VERSION is still {new!r}.\n\n"
        f"{differences}\n\n"
        f"Bump CURRENT_SCHEMA_VERSION in {_VERSION_FILE}, add a SCHEMA_VERSIONS "
        "entry and register a migration handler; "
        ".claude/rules/python/schema-versioning.md has the steps. If no bump is "
        "needed, a maintainer can add the label 0-ci:schema-audit-ok."
    )


def main(argv: list[str] | None = None) -> int:
    """Run the audit in the current directory and return its exit code."""
    parser = argparse.ArgumentParser(description=__doc__.partition("\n")[0])
    parser.add_argument(
        "--base",
        default="origin/master",
        help="Git ref to compare against (default: origin/master).",
    )
    args = parser.parse_args(argv)

    try:
        missing = _audit(resolve_merge_base(args.base))
    except (subprocess.CalledProcessError, OSError, SyntaxError, ValueError) as exc:
        detail = getattr(exc, "stderr", "")
        print(
            f"[schema-version-audit] cannot compare: {exc}\n{detail}\n"
            "If the pull request has to leave it so, a maintainer can add the label "
            "0-ci:schema-audit-ok.",
            file=sys.stderr,
        )
        return 2
    if missing:
        print(f"[schema-version-audit] FAILED\n\n{missing}", file=sys.stderr)
        return 1
    print("[schema-version-audit] OK")
    return 0


if __name__ == "__main__":
    # The paths above are relative to the repository root.
    os.chdir(Path(__file__).resolve().parents[2])
    sys.exit(main())
