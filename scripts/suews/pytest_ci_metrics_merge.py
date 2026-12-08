r"""Merge a source lane's parallel and serial pytest passes into one metrics document.

A lane may run its ``serial`` modules in a second pytest invocation without
xdist workers (gh#2705), so that a heavy module fixture does not compete with
the other workers for the runner's CPUs. The consumers of a lane's metrics
(the core-test guard, the cost-marker and duration checks, the step summary)
expect one document per lane and shard, so the two passes' documents are
merged into one rather than published side by side.

The command is a pure file-to-file step::

    python scripts/suews/pytest_ci_metrics_merge.py merge \
        --output STAGING --summary-output SUMMARY_STAGING \
        --parallel-status N --serial-status M PARALLEL SERIAL

It reads the two passes' documents, revalidates each for structure and
consistency with ``validate_lane_document`` (imported from
``pytest_ci_metrics.py``, the one validator), checks that each document
records the exit status its pytest pass was observed to return, and writes
two new files: the merged document at ``STAGING`` and its step-summary table
at ``SUMMARY_STAGING``. It refuses to run when either output path exists
already or when any two of the four paths name the same file. It never
deletes or modifies a file it did not create in this run and never writes
``GITHUB_STEP_SUMMARY``; publishing the two files is the caller's step. On
any failure it removes only the files it created, prints one plain error line
on stderr and exits 1.
"""

from __future__ import annotations

import argparse
from datetime import UTC, datetime
import itertools
import json
import os
from pathlib import Path
import sys
from typing import Any, NoReturn

if __package__:
    from .pytest_ci_metrics import (
        NO_TESTS_COLLECTED,
        OUTCOME_NAMES,
        SESSION_PHASES,
        certification,
        create_new_file,
        inventory_of,
        one_line,
        summary_lines,
        validate_lane_document,
    )
else:
    sys.path.insert(0, str(Path(__file__).resolve().parent))
    from pytest_ci_metrics import (
        NO_TESTS_COLLECTED,
        OUTCOME_NAMES,
        SESSION_PHASES,
        certification,
        create_new_file,
        inventory_of,
        one_line,
        summary_lines,
        validate_lane_document,
    )

# The fields a lane document owns, section by section, as the plugin writes
# them. The merged document is built from these only, so a key the plugin
# does not write (a sidecar's top-level `kind`, say) never passes through.
ENVIRONMENT_KEYS = ("github_job", "hardware", "python", "runner_arch", "runner_os")
EXECUTION_KEYS = (
    "effective_worker_count",
    "worker_finish_skew_seconds",
    "worker_tail_over_median_seconds",
    "workers",
    "xdist",
)
WORKER_KEYS = (
    "busy_duration_seconds",
    "finished_at_seconds",
    "node_count",
    "node_id_sha256",
    "node_ids",
    "peak_rss_bytes",
    "worker_id",
)
MEASUREMENT_KEYS = ("available", "method", "reason", "status", "unit", "value")
TEST_RECORD_KEYS = (
    "cpu_method",
    "cpu_seconds",
    "marker_reasons",
    "markers",
    "node_id",
    "outcome",
    "teardown_finished",
    "wall_seconds",
)
WARNING_KEYS = ("category", "count", "fingerprint", "message", "normalised_message")
# Longest error line printed; a reason that names many defects is cut here.
ERROR_LINE_LIMIT = 1000


class MetricsMergeError(ValueError):
    """Raised when two metrics documents cannot be merged exactly."""


def _owned(mapping: dict[str, Any], keys: tuple[str, ...]) -> dict[str, Any]:
    """Return the entries of ``mapping`` named in ``keys``, in that order."""
    return {key: mapping[key] for key in keys if key in mapping}


def _require_valid(payload: Any, label: str) -> list[str]:
    """Return a pass's node ids once it is certified and revalidated.

    The plugin's own ``certification`` must say ``complete``, and the document
    is revalidated here for structure and consistency with
    ``validate_lane_document``; a document that no longer passes is refused.
    """
    if not isinstance(payload, dict):
        raise MetricsMergeError(f"{label}: not a JSON object")
    stamp = payload.get("certification")
    if not isinstance(stamp, dict) or stamp.get("complete") is not True:
        stated = stamp.get("reasons") if isinstance(stamp, dict) else None
        if isinstance(stated, list) and stated:
            detail = "; ".join(str(reason) for reason in stated)
        elif stamp is None:
            detail = "it carries no certification"
        else:
            detail = f"its certification is {stamp!r:.80}"
        raise MetricsMergeError(f"{label}: not certified complete ({detail})")
    reasons = validate_lane_document(payload)
    if reasons:
        raise MetricsMergeError(
            f"{label}: certified complete, but fails revalidation "
            f"({'; '.join(reasons)})"
        )
    return [record["node_id"] for record in payload["tests"]]


def _require_observed_status(
    payload: dict[str, Any], observed: int | None, label: str
) -> None:
    """Refuse a document whose exit status differs from its observed pass.

    ``observed`` is pytest's raw exit status as the caller saw it, 5 included:
    a pass that selected nothing exits 5 and its document records 5.
    """
    if observed is None:
        return
    recorded = payload["result"]["exit_code"]
    if recorded != observed:
        raise MetricsMergeError(
            f"{label}: pytest exited {observed}, but its document records exit "
            f"status {recorded}"
        )


def _selected_nothing(document: dict[str, Any]) -> bool:
    """Return whether a pass selected no tests (pytest exit status 5)."""
    return (
        document["result"]["exit_code"] == NO_TESTS_COLLECTED
        and document["inventory"]["node_count"] == 0
    )


def _combined_exit_code(document: dict[str, Any], serial: dict[str, Any]) -> int:
    """Return the larger exit status of the passes that selected tests, else 5."""
    codes = [
        int(payload["result"]["exit_code"])
        for payload in (document, serial)
        if not _selected_nothing(payload)
    ]
    return max(codes) if codes else int(document["result"]["exit_code"])


def _combined_measurement(
    first: dict[str, Any], second: dict[str, Any], combine: Any
) -> dict[str, Any]:
    """Combine two resource measurements; an unavailable one makes the total unknown."""
    if first["available"] and second["available"]:
        return {
            **_owned(first, MEASUREMENT_KEYS),
            "value": combine(first["value"], second["value"]),
        }
    return _owned(first if not first["available"] else second, MEASUREMENT_KEYS)


def _merged_warnings(
    first: list[dict[str, Any]], second: list[dict[str, Any]]
) -> list[dict[str, Any]]:
    """Add the counts of warnings with the same category and normalised message."""
    merged: dict[tuple[str, str], dict[str, Any]] = {}
    for record in [*first, *second]:
        key = (record["category"], record["normalised_message"])
        if key in merged:
            merged[key]["count"] += record["count"]
        else:
            merged[key] = _owned(record, WARNING_KEYS)
    return [merged[key] for key in sorted(merged)]


def merge_serial_pass(
    document: dict[str, Any],
    serial: dict[str, Any],
    *,
    parallel_status: int | None = None,
    serial_status: int | None = None,
) -> dict[str, Any]:
    """Fold the document of a lane's serial pass into its parallel pass's document.

    Parameters
    ----------
    document : dict
        Metrics of the parallel (xdist) pass; it names the lane's artefact.
    serial : dict
        Metrics of the pass that ran the ``serial`` modules without workers,
        over the same shard.
    parallel_status, serial_status : int, optional
        pytest's raw exit status for each pass as the caller observed it (5
        included). When given, each must equal the status its document
        records.

    Returns
    -------
    dict
        One schema-2 document built only from the fields a lane document
        owns. ``tests`` and ``inventory`` cover the node ids of both passes;
        ``result`` adds the outcomes and keeps the larger exit status of the
        passes that selected tests (so 1 over 0), or status 5 when neither
        did; each of the ``SESSION_PHASES`` adds, since the passes run one
        after the other; process-tree CPU seconds and sample counts add, peak
        RSS values take the larger, and warnings with the same category and
        normalised message add their counts. ``execution`` still describes the
        parallel pass (its xdist workers and their finish spread) and gains
        ``serial_pass``, a summary of the second invocation. A serial pass that
        selected nothing (exit status 5, no tests) adds no tests or outcomes
        and leaves the exit status to the parallel pass, but its collection
        time and resource use are still counted: it was a real pytest
        invocation on the runner. ``certification`` is recomputed for the
        merged document by `validate_lane_document`.

    Raises
    ------
    MetricsMergeError
        If either document is not certified complete by the plugin or fails
        revalidation with `validate_lane_document`; if an observed status
        differs from the status its document records; if a node id ran in
        both passes; or if the merged document fails `validate_lane_document`.
        Both documents are revalidated whatever their exit status, so a pass
        that selected nothing cannot carry an inconsistent partner through.
    """
    parallel_ids = _require_valid(document, "parallel pass")
    serial_ids = _require_valid(serial, "serial pass")
    _require_observed_status(document, parallel_status, "parallel pass")
    _require_observed_status(serial, serial_status, "serial pass")
    shared = sorted(set(parallel_ids) & set(serial_ids))
    if shared:
        raise MetricsMergeError(
            f"{len(shared)} tests ran in both passes, for example {shared[0]}"
        )

    def phase_sum(name: str) -> dict[str, float]:
        return {
            "duration_seconds": round(
                document["phases"][name]["duration_seconds"]
                + serial["phases"][name]["duration_seconds"],
                6,
            )
        }

    resources = document["resources"]
    serial_resources = serial["resources"]
    execution = document["execution"]
    merged_resources = {
        "sample_count": resources["sample_count"] + serial_resources["sample_count"],
        "process_tree_cpu_seconds": _combined_measurement(
            resources["process_tree_cpu_seconds"],
            serial_resources["process_tree_cpu_seconds"],
            lambda first, second: round(first + second, 6),
        ),
        "process_tree_peak_rss_bytes": _combined_measurement(
            resources["process_tree_peak_rss_bytes"],
            serial_resources["process_tree_peak_rss_bytes"],
            max,
        ),
        "controller_peak_rss_bytes": _combined_measurement(
            resources["controller_peak_rss_bytes"],
            serial_resources["controller_peak_rss_bytes"],
            max,
        ),
    }
    if "sample_interval_seconds" in resources:
        merged_resources["sample_interval_seconds"] = resources[
            "sample_interval_seconds"
        ]
    merged = {
        "schema_version": document["schema_version"],
        "generated_at": datetime.now(UTC).isoformat().replace("+00:00", "Z"),
        "environment": _owned(document["environment"], ENVIRONMENT_KEYS),
        "result": {
            "collection_errors": [
                *document["result"]["collection_errors"],
                *serial["result"]["collection_errors"],
            ],
            "exit_code": _combined_exit_code(document, serial),
            "interrupted": document["result"]["interrupted"]
            or serial["result"]["interrupted"],
            "outcomes": {
                name: document["result"]["outcomes"][name]
                + serial["result"]["outcomes"][name]
                for name in OUTCOME_NAMES
            },
            "workers_lost": [
                *document["result"]["workers_lost"],
                *serial["result"]["workers_lost"],
            ],
        },
        "phases": {name: phase_sum(name) for name in SESSION_PHASES},
        "inventory": inventory_of(parallel_ids + serial_ids),
        "execution": {
            **_owned(execution, EXECUTION_KEYS),
            "workers": [_owned(worker, WORKER_KEYS) for worker in execution["workers"]],
            "serial_pass": {
                "effective_worker_count": serial["execution"]["effective_worker_count"],
                "exit_code": serial["result"]["exit_code"],
                "node_count": serial["inventory"]["node_count"],
                "session_seconds": serial["phases"]["session"]["duration_seconds"],
                "tests_seconds": serial["phases"]["tests"]["duration_seconds"],
                "xdist": serial["execution"]["xdist"],
            },
        },
        "resources": merged_resources,
        "tests": sorted(
            (
                _owned(record, TEST_RECORD_KEYS)
                for record in [*document["tests"], *serial["tests"]]
            ),
            key=lambda record: record["node_id"],
        ),
        "warnings": _merged_warnings(document["warnings"], serial["warnings"]),
    }
    merged["certification"] = certification(merged)
    if not merged["certification"]["complete"]:
        raise MetricsMergeError(
            "the merged document fails validation ("
            + "; ".join(merged["certification"]["reasons"])
            + ")"
        )
    return merged


def _load_document(path: Path, label: str) -> dict[str, Any]:
    """Read one pass's metrics, turning an input failure into a refusal."""
    if not path.is_file():
        raise MetricsMergeError(f"{label}: {path} was not written")
    try:
        document = json.loads(path.read_text(encoding="utf-8"))
    except (OSError, UnicodeDecodeError) as error:
        raise MetricsMergeError(
            f"{label}: {path} could not be read ({error})"
        ) from error
    except ValueError as error:
        raise MetricsMergeError(
            f"{label}: {path} is not valid JSON ({error})"
        ) from error
    if not isinstance(document, dict):
        raise MetricsMergeError(f"{label}: {path} does not hold a JSON object")
    return document


def _refuse_unsafe_paths(named: dict[str, Path], outputs: tuple[str, ...]) -> None:
    """Refuse an output that exists already, or any two paths naming one file.

    Two paths alias when they resolve to the same path, or when both exist
    and ``os.path.samefile`` says they are one file (a hard link included).
    """
    for label in outputs:
        if os.path.lexists(named[label]):
            raise MetricsMergeError(
                f"{label} {named[label]} exists already; the merge writes only "
                "new files"
            )
    for (first, first_path), (second, second_path) in itertools.combinations(
        named.items(), 2
    ):
        same = first_path.resolve() == second_path.resolve()
        if not same and first_path.exists() and second_path.exists():
            same = os.path.samefile(first_path, second_path)
        if same:
            raise MetricsMergeError(
                f"{first} {first_path} and {second} {second_path} name the same file"
            )


def _error_line(error: BaseException, problems: list[str]) -> str:
    """Render a failure, and anything cleanup could not undo, as one line."""
    if isinstance(error, MetricsMergeError):
        reason = str(error)
    else:
        reason = f"{type(error).__name__}: {error}"
    text = f"metrics not merged: {reason}"
    for problem in problems:
        text += f"; also: {problem}"
    return one_line(text, ERROR_LINE_LIMIT)


def _remove_created(created: list[Path]) -> list[str]:
    """Remove the files this run created; return what could not be removed."""
    problems = []
    for path in created:
        try:
            path.unlink(missing_ok=True)
        except OSError as error:
            problems.append(f"{path} could not be removed ({error})")
    return problems


def _stage(args: argparse.Namespace, created: list[Path]) -> dict[str, Any]:
    """Check the paths, merge, and write the two staged files; return the merge.

    Each file is appended to ``created`` once this run has created it, and
    not before, so a file that was already there is never removed.
    """
    _refuse_unsafe_paths(
        {
            "--output": args.output,
            "--summary-output": args.summary_output,
            "parallel": args.parallel,
            "serial": args.serial,
        },
        ("--output", "--summary-output"),
    )
    merged = merge_serial_pass(
        _load_document(args.parallel, "parallel pass"),
        _load_document(args.serial, "serial pass"),
        parallel_status=args.parallel_status,
        serial_status=args.serial_status,
    )
    document_text = json.dumps(merged, indent=2, sort_keys=True) + "\n"
    summary_text = "\n".join(summary_lines(merged))
    for path, text in (
        (args.output, document_text),
        (args.summary_output, summary_text),
    ):
        try:
            descriptor = create_new_file(path)
        except FileExistsError as error:
            raise MetricsMergeError(
                f"{path} exists already; the merge writes only new files"
            ) from error
        created.append(path)
        with os.fdopen(descriptor, "wb") as handle:
            handle.write(text.encode("utf-8"))
    return merged


def _merge_command(args: argparse.Namespace) -> int:
    """Merge two passes' documents into two new files; see the module docstring.

    Every exception is caught here, at the command boundary: the files this
    run created are removed and one plain line goes to stderr.
    """
    created: list[Path] = []
    try:
        merged = _stage(args, created)
    except Exception as error:
        print(_error_line(error, _remove_created(created)), file=sys.stderr)
        return 1
    serial_pass = merged["execution"]["serial_pass"]
    print(
        f"merged the serial pass ({serial_pass['node_count']} tests, exit status "
        f"{serial_pass['exit_code']}) with the parallel pass into {args.output} "
        f"({merged['inventory']['node_count']} tests in all)"
    )
    return 0


class _Parser(argparse.ArgumentParser):
    """Argument parser whose usage errors are one plain line on stderr."""

    def error(self, message: str) -> NoReturn:
        self.exit(2, f"{self.prog}: {one_line(message, ERROR_LINE_LIMIT)}\n")


def _status(text: str) -> int:
    """Parse an exit status: an int from 0 to 255."""
    try:
        value = int(text)
    except ValueError:
        value = -1
    if not 0 <= value <= 255:
        raise argparse.ArgumentTypeError(f"not an exit status: {text!r}")
    return value


def main(argv: list[str] | None = None) -> int:
    """Command-line entry point; see the module docstring."""
    parser = _Parser(
        prog="pytest_ci_metrics_merge.py",
        description="Merge a lane's parallel and serial pytest metrics documents.",
    )
    commands = parser.add_subparsers(dest="command", required=True)
    merge = commands.add_parser(
        "merge",
        help="Merge a lane's parallel and serial passes into one document.",
    )
    merge.add_argument(
        "--output",
        type=Path,
        required=True,
        help="new file for the merged document; must not exist",
    )
    merge.add_argument(
        "--summary-output",
        type=Path,
        required=True,
        help="new file for the merged step-summary table; must not exist",
    )
    merge.add_argument(
        "--parallel-status",
        type=_status,
        required=True,
        help="pytest's raw exit status for the parallel pass",
    )
    merge.add_argument(
        "--serial-status",
        type=_status,
        required=True,
        help="pytest's raw exit status for the serial pass",
    )
    merge.add_argument("parallel", type=Path, help="metrics of the parallel pass")
    merge.add_argument("serial", type=Path, help="metrics of the serial pass")
    args = parser.parse_args(argv)
    return _merge_command(args)


if __name__ == "__main__":
    raise SystemExit(main())
