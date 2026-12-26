"""The jobs of a CI run: what each waits for and hands on, and how the time is analysed."""

from __future__ import annotations

from collections.abc import Mapping, Set as AbstractSet
from fnmatch import fnmatchcase
from functools import cache
from graphlib import TopologicalSorter
import json
from pathlib import Path
import re
from typing import Any, NamedTuple

import pytest
import yaml

from scripts.suews import analyse_ci_run, tolerance_spread
from scripts.suews.analyse_ci_run import TargetNotCompletedError, analyse_run

pytestmark = [pytest.mark.tooling, pytest.mark.contract("C-TOOLING")]

REPO_ROOT = Path(__file__).resolve().parents[2]
GATE = "PR build validation"


# ---- The analysis of a run (scripts/suews/analyse_ci_run.py) ----


def _at(second: int) -> str:
    return f"2026-07-15T00:{second // 60:02}:{second % 60:02}Z"


def _job(
    name: str,
    created: int,
    started: int,
    completed: int,
    steps: tuple[tuple[str, int, int], ...] = (),
) -> dict[str, Any]:
    """Return a job as the Jobs API gives it, with times in seconds of the run."""
    return {
        "name": name,
        "created_at": _at(created),
        "started_at": _at(started),
        "completed_at": _at(completed),
        "status": "completed",
        "conclusion": "success",
        "steps": [
            {"name": step, "started_at": _at(start), "completed_at": _at(end)}
            for step, start, end in steps
        ],
    }


RUN = {"id": 42, "created_at": _at(0), "event": "pull_request", "head_sha": "abc"}
JOBS = [
    _job("Detect", 0, 2, 10),
    _job("Build / linux", 10, 11, 40),
    _job("Build / windows", 10, 15, 75, steps=(("Get", 15, 20), ("Build", 20, 75))),
    {**_job("Build / macos", 76, 76, 76), "conclusion": "skipped"},
    _job(GATE, 77, 80, 90),
    _job("Report", 90, 91, 120),
    _job("CI observability summary", 90, 92, 95),
]
NEEDS = {"Build / *": ["Detect"], GATE: ["Build / *"], "Report": [GATE]}


def _arguments(
    folder: Path, monkeypatch: pytest.MonkeyPatch, jobs: dict[str, Any]
) -> tuple[Path, Path]:
    """Prepare a call of the script; return where it puts its metrics and its summary."""
    arguments = ["analyse_ci_run.py"]
    for name, payload in {"run": RUN, "jobs": jobs, "needs": NEEDS}.items():
        (folder / name).write_text(json.dumps(payload), encoding="utf-8")
        arguments += [f"--{name}-json", str(folder / name)]
    output, summary = folder / "metrics.json", folder / "summary.md"
    arguments += ["--output", str(output), "--summary", str(summary)]
    monkeypatch.setattr("sys.argv", arguments)
    return output, summary


@pytest.mark.core
def test_a_run_is_split_into_handing_over_queueing_and_running(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    """The path to the gate follows the job that finished last of those needed.

    A job that was skipped and the job that writes the summary do not count.
    """
    output, summary = _arguments(tmp_path, monkeypatch, {"jobs": JOBS})
    assert analyse_ci_run.main() == 0
    metrics = json.loads(output.read_text(encoding="utf-8"))

    assert metrics["workflow"]["elapsed_seconds"] == 90
    assert metrics["workflow"]["gate_completed_at"] == _at(90)
    assert metrics["observed_critical_path"] == {
        "target_job": GATE,
        "job_names": ["Detect", "Build / windows", GATE],
        "orchestration_delay_seconds": 2,
        "runner_queue_seconds": 2 + 5 + 3,
        "execution_seconds": 8 + 60 + 10,
        "duration_seconds": 90,
        "max_fan_in_spread_seconds": 75 - 40,
    }
    records = {job["name"]: job for job in metrics["jobs"]}
    assert records["Build / windows"]["steps"] == [
        {"name": "Get", "duration_seconds": 5},
        {"name": "Build", "duration_seconds": 55},
    ]
    gate = records[GATE]
    assert gate["declared_dependencies"] == ["Build / linux", "Build / windows"]
    assert gate["ready_offset_seconds"] == 75
    assert "CI observability summary" not in records

    table = summary.read_text(encoding="utf-8")
    assert f"`Detect -> Build / windows -> {GATE}`" in table
    for row in ("hand-off | 2.0", "queue | 10.0", "execution | 78.0", "Total | 90.0"):
        assert f" {row} s |" in table


@pytest.mark.core
@pytest.mark.parametrize(
    ("gate", "error", "reason"),
    [
        pytest.param(
            {"status": "in_progress", "conclusion": None, "completed_at": None},
            TargetNotCompletedError,
            f"'{GATE}' is 'in_progress'",
            id="running",
        ),
        pytest.param(
            {"completed_at": None},
            TargetNotCompletedError,
            f"'{GATE}' is 'completed'",
            id="no-completion-time-yet",
        ),
        # The workflow and the pattern no longer agree.
        pytest.param({"name": "Renamed"}, ValueError, "found 0", id="missing"),
    ],
)
def test_a_gate_the_jobs_api_does_not_show_as_finished(
    tmp_path: Path,
    monkeypatch: pytest.MonkeyPatch,
    gate: dict[str, Any],
    error: type[ValueError],
    reason: str,
) -> None:
    """The API lags behind: the summary job then skips, and fails for a missing gate."""
    jobs = {"jobs": [{**job, **gate} if job["name"] == GATE else job for job in JOBS]}
    with pytest.raises(ValueError, match=reason) as raised:
        analyse_run(RUN, jobs, declared_needs=NEEDS)
    assert type(raised.value) is error

    output, summary = _arguments(tmp_path, monkeypatch, jobs)
    if error is ValueError:
        with pytest.raises(ValueError, match=reason):
            analyse_ci_run.main()
    else:
        assert analyse_ci_run.main() == 0
        assert reason in summary.read_text(encoding="utf-8")
    assert not output.exists()


# ---- The jobs of the build workflow and of the workflows it calls ----

PLATFORMS = (
    ("manylinux", "x86_64"),
    ("macosx", "arm64"),
    ("macosx", "x86_64"),
    ("win", "AMD64"),
)

# What the expressions in the names of jobs and artefacts stand for in one run.
VALUES = {
    **dict.fromkeys(
        (
            "fromJson(inputs.python_json)[0]",
            "inputs.build_python",
            "inputs.python",
            "matrix.cell.python_version",
            "matrix.python",
            "matrix.python_version",
        ),
        "cp312",
    ),
    **dict.fromkeys(
        (
            "inputs.artifact_prefix",
            "matrix.cell.shard && format(' shard {0}', matrix.cell.shard) || ''",
            "matrix.cell.shard && format('-shard-{0}', matrix.cell.shard) || ''",
            "matrix.shard && format(' shard {0}', matrix.shard) || ''",
        ),
        "",
    ),
    "env.METRICS_NAME": "physics-cp312-manylinux-x86_64",
    "github.run_id": "42",
    "matrix.shard": "1",
}


class Job(NamedTuple):
    """A job, the names of the jobs it waits for, and what its expressions stand for."""

    spec: dict[str, Any]
    waits_for: AbstractSet[str]
    values: Mapping[str, str]


@cache
def _github(path: str) -> dict[str, Any]:
    """Return a workflow or an action as YAML."""
    return yaml.safe_load((REPO_ROOT / ".github" / path).read_text(encoding="utf-8"))


def _fill(text: str, values: Mapping[str, str]) -> str:
    return re.sub(r"\$\{\{ (.+?) \}\}", lambda found: values[found[1]], text)


def _asked_for(job: dict[str, Any], passed: Mapping[str, Any], platform: str) -> bool:
    """Whether the caller passes the inputs that the job runs for."""
    inputs = re.findall(r"inputs\.(\w+)", job.get("if", ""))
    values = [str(passed.get(name, "")) for name in inputs]
    linux_only = any("== 'manylinux'" in value for value in values)
    return all(values) and (platform == "manylinux" or not linux_only)


@cache
def jobs_of_a_run() -> dict[str, Job]:
    """Return every job under the name GitHub shows, ``<caller> / <job>`` for a called one."""
    run: dict[str, Job] = {}

    def add(
        file: str,
        waits_for: AbstractSet[str],
        values: Mapping[str, str],
        passed: Mapping[str, Any] | None = None,
        prefix: str = "",
    ) -> AbstractSet[str]:
        jobs = _github(f"workflows/{file}")["jobs"]
        needs = {key: job.get("needs", []) for key, job in jobs.items()}
        needs = {key: [n] if isinstance(n, str) else n for key, n in needs.items()}
        names: dict[str, set[str]] = {}
        for key in TopologicalSorter(needs).static_order():
            job = jobs[key]
            platform = values.get("matrix.buildplat[1]")
            if set(needs[key]) - names.keys() or (
                passed is not None and not _asked_for(job, passed, platform or "")
            ):
                continue  # not run, like every job that needs it
            names[key] = set()
            before = waits_for.union(*(names[need] for need in needs[key]))
            several = platform is None and "matrix.buildplat[1]" in job["name"]
            for name, arch in PLATFORMS if several else ((None, None),):
                own = dict(values)
                if several:
                    own |= {"matrix.buildplat[1]": name, "matrix.buildplat[2]": arch}
                label = prefix + _fill(job["name"], own)
                if "uses" not in job:
                    assert label not in run, f"two jobs are called {label!r}"
                    run[label] = Job(job, before, own)
                    names[key].add(label)
                    continue
                own["matrix.cell.lane"] = key.removesuffix("_tests")
                given = job.get("with", {})
                own |= {
                    f"inputs.{k}": v for k, v in given.items() if "${{" not in str(v)
                }
                called = job["uses"].rsplit("/", 1)[1]
                names[key] |= add(called, before, own, given, f"{label} / ")
        return set().union(*names.values())

    add("build-publish_to_pypi.yml", set(), VALUES)
    return run


def _all_before(name: str, waits_for: Mapping[str, AbstractSet[str]]) -> set[str]:
    """Return the jobs that finish before this one starts, directly or not."""
    before: set[str] = set()
    todo = [name]
    while todo:
        new = waits_for[todo.pop()] - before
        before |= new
        todo += new
    return before


@pytest.mark.core
def test_the_declared_needs_repeat_those_of_the_workflow_files() -> None:
    """The record of a run lacks them, so ``analyse_run`` reads them from a file."""
    declared = _github("ci-metrics-needs.json")
    run = jobs_of_a_run()
    jobs = {"jobs": [_job(name, 0, 0, 1) for name in run]}
    analysed = analyse_run(RUN, jobs, declared_needs=declared)["jobs"]
    in_the_file = {job["name"]: {*job["declared_dependencies"]} for job in analysed}
    in_the_workflows = {name: job.waits_for for name, job in run.items()}

    entries = {
        pattern: {name for name in run if fnmatchcase(name, pattern)}
        for pattern in declared
    }
    # Runs from before the coverage job had shards are still analysed.
    unsharded = "Build and test (manylinux x86_64) / Python coverage (Linux cp312)"
    assert [pattern for pattern, names in entries.items() if not names] == [unsharded]
    for name in {GATE, *_all_before(GATE, in_the_workflows)}.union(*entries.values()):
        assert _all_before(name, in_the_file) == _all_before(name, in_the_workflows), (
            name
        )


def _artefacts(job: Job, action: str) -> set[str]:
    """Return the names or patterns a job passes to ``<action>-artifact``."""
    steps = list(job.spec["steps"])
    if any("/actions/build-suews" in step.get("uses", "") for step in steps):
        steps += _github("actions/build-suews/action.yml")["runs"]["steps"]
    values = {
        **job.values,
        "inputs.buildplat_name": job.values.get("matrix.buildplat[1]", ""),
        "inputs.buildplat_arch": job.values.get("matrix.buildplat[2]", ""),
    }
    return {
        _fill(step["with"].get("name") or step["with"]["pattern"], values)
        for step in steps
        if f"/{action}-artifact@" in step.get("uses", "")
    }


def test_a_job_downloads_what_a_job_before_it_uploaded() -> None:
    """Most of these jobs run at night or for a release, so a wrong name shows late."""
    run = jobs_of_a_run()
    waits_for = {name: job.waits_for for name, job in run.items()}
    for name, job in run.items():
        there = set().union(
            *(
                _artefacts(run[other], "upload")
                for other in _all_before(name, waits_for)
            )
        )
        for wanted in _artefacts(job, "download"):
            assert any(fnmatchcase(found, wanted) for found in there), (name, wanted)


@pytest.mark.parametrize("publisher", ["deploy_testpypi", "deploy_pypi"])
def test_only_release_wheels_are_published(publisher: str) -> None:
    """Not the checked build's wheels, the MCP package or the test records."""
    job = _github("workflows/build-publish_to_pypi.yml")["jobs"][publisher]
    # The publishing action looks only at the top of its folder, so the wheels
    # must not land in one folder per artefact.
    download, publish = (
        next(s["with"] for s in job["steps"] if action in s.get("uses", ""))
        for action in ("/download-artifact@", "/gh-action-pypi-publish@")
    )
    assert download["merge-multiple"] is True
    assert download["path"] == publish["packages-dir"]

    run = jobs_of_a_run()
    (pattern,) = _artefacts(run[job["name"]], "download")
    assert {
        name
        for name, job in run.items()
        if any(fnmatchcase(found, pattern) for found in _artefacts(job, "upload"))
    } == {
        f"Build and test ({name} {arch}) / wheel | cp312 | {name} {arch}"
        for name, arch in PLATFORMS
    }


def test_what_the_build_workflow_asks_of_the_jobs_that_measure_or_publish() -> None:
    """With another value each of them would still pass."""
    jobs = _github("workflows/build-publish_to_pypi.yml")["jobs"]
    release = "${{ inputs.build_profile || 'release' }}"
    assert jobs["build_wheels"]["with"]["build_profile"] == release
    checked = jobs["build_wheels_checked"]["with"]
    assert (checked["build_profile"], checked["test_tier"]) == ("checked", "all")
    # A tolerance is derived from the oldest and the newest Python together
    # (``.claude/rules/tests/patterns.md``).
    assert jobs["tolerance_spread"]["with"]["python_json"] == (
        "${{ needs.determine_matrix.outputs.bookend_python }}"
    )


def test_caller_matrix_jobs_are_reusable_workflow_calls() -> None:
    """GitHub then shows its jobs as one group (``.claude/rules/ci/conventions.md``)."""
    assert not [
        key
        for key, job in _github("workflows/build-publish_to_pypi.yml")["jobs"].items()
        if "matrix" in job.get("strategy", {}) and "uses" not in job
    ]


def test_the_coverage_shards_agree_with_each_other_and_with_the_test_lanes() -> None:
    """They only record: no failure of theirs may stop the wheel job they run beside."""
    jobs = _github("workflows/build-wheels-reusable.yml")["jobs"]
    shard, combine = jobs["python_coverage"], jobs["python_coverage_combine"]
    assert shard["continue-on-error"] is combine["continue-on-error"] is True

    def step(job: dict[str, Any], text: str) -> dict[str, Any]:
        (found,) = (
            s for s in job["steps"] if text in f"{s.get('run')} {s.get('uses')}"
        )
        return found

    def pins(job: dict[str, Any]) -> set[str]:
        text = " ".join(s.get("run", "") for s in job["steps"])
        return set(re.findall(r"[\w-]+==[\w.]+", text))

    lane = _github("workflows/test-wheel-lane-reusable.yml")["jobs"]["wheel_lane"]
    added = pins(shard) - pins(lane)
    assert pins(lane) <= pins(shard)
    assert {pin.split("==")[0] for pin in added} == {"pytest-cov", "coverage"}
    assert pins(combine) == {pin for pin in added if pin.startswith("coverage==")}

    run, stage = step(shard, "--suews-shard"), step(shard, "coverage_shards.py stage")
    parts = shard["strategy"]["matrix"]["shard"]
    assert parts == list(range(1, len(parts) + 1))
    total = str(len(parts))
    assert run["env"].items() <= stage["env"].items()
    assert run["env"]["SHARD_TOTAL"] == total
    assert shard["name"].endswith(f"-of-{total})")
    assert (
        f"--expected-shards {total} "
        in step(combine, "coverage_shards.py combine")["run"]
    )
    # A run that its own time limit stops must not be staged as a whole shard.
    assert run["timeout-minutes"] < shard["timeout-minutes"]
    assert f"steps.{run['id']}.outputs.shard_completed == 'true'" in stage["if"]
    upload = step(shard, "upload-artifact")
    assert f"steps.{stage['id']}.outcome == 'success'" in upload["if"]
    assert f"--out-dir {upload['with']['path'].rstrip('/')}" in stage["run"]
    download = step(combine, "download-artifact")
    name = upload["with"]["name"]
    assert name == "python-coverage-shard-${{ matrix.shard }}-of-" + total
    assert download["with"]["pattern"] == name.replace("${{ matrix.shard }}", "*")
    merge = step(combine, "coverage_shards.py combine")
    assert f"--shards-dir {download['with']['path'].rstrip('/')} " in merge["run"]
    publish = step(combine, "upload-artifact")
    assert f"steps.{merge['id']}.outcome == 'success'" in publish["if"]
    for path in publish["with"]["path"].split():
        assert path in merge["run"]


@pytest.mark.core
def test_tolerance_spread_finds_the_sample_test_and_follows_no_link(
    tmp_path: Path,
) -> None:
    """``tolerance_spread.py`` imports the full-year comparison from the test itself."""
    tests = REPO_ROOT / "test"
    assert tolerance_spread._resolve_sample_test_dir(tests) == tests / "physics"

    (tmp_path / "physics").mkdir()
    with pytest.raises(FileNotFoundError, match=r"test_sample_output\.py not found"):
        tolerance_spread._resolve_sample_test_dir(tmp_path)
    link = tmp_path / "physics/test_sample_output.py"
    try:
        link.symlink_to(tests / "physics/test_sample_output.py")
    except OSError:
        pytest.skip(reason="this system does not let the test create a symlink")
    with pytest.raises(ValueError, match="Symlink or junction"):
        tolerance_spread._resolve_sample_test_dir(tmp_path)
