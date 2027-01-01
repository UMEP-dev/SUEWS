"""What a change sets off in CI: path filters, labels, and the steps that decide."""

from __future__ import annotations

from collections.abc import Iterator, Sequence
from copy import deepcopy
from functools import cache
from graphlib import TopologicalSorter
import importlib.util
import json
import os
from pathlib import Path
import re
import shutil
import subprocess
import sys
import tomllib
from typing import Any

import pytest
import yaml

from scripts.suews.ci_test_layout import lane_cells

pytestmark = [pytest.mark.tooling, pytest.mark.contract("C-TOOLING")]

REPO_ROOT = Path(__file__).resolve().parents[2]
WORKFLOWS = REPO_ROOT / ".github/workflows"
BUILD = "build-publish_to_pypi.yml"
WHEELS = "build-wheels-reusable.yml"
WHEEL_LANE = "test-wheel-lane-reusable.yml"
SOURCE_LANE = "test-source-lane-reusable.yml"
BASE_SHA = (
    "${{ github.event.pull_request.base.sha || github.event.merge_group.base_sha }}"
)

runs_steps = pytest.mark.skipif(
    os.name == "nt" or not (shutil.which("bash") and shutil.which("jq")),
    reason="the steps of a workflow run under bash, with jq, on Linux",
)


@pytest.fixture(autouse=True)
def no_other_repository(monkeypatch: pytest.MonkeyPatch) -> None:
    """A git hook that runs these tests names its own repository to every git."""
    for name in ("GIT_DIR", "GIT_INDEX_FILE", "GIT_WORK_TREE"):
        monkeypatch.delenv(name, raising=False)


@cache
def workflow(name: str) -> dict[str, Any]:
    """Return a workflow as YAML, its triggers under ``on`` (which YAML reads as true)."""
    data = yaml.safe_load((WORKFLOWS / name).read_text(encoding="utf-8"))
    return {**data, "on": data[True] if True in data else data["on"]}


def job_of(job: str, name: str = BUILD) -> dict[str, Any]:
    """Return a job of a workflow."""
    return workflow(name)["jobs"][job]


def called_by(name: str) -> set[str]:
    """Return the workflows that a workflow calls, and those that they call."""
    jobs = workflow(name)["jobs"].values()
    direct = {Path(job["uses"]).name for job in jobs if "uses" in job}
    return direct.union(*map(called_by, direct))


WORKFLOWS_OF_A_RUN = {BUILD, *called_by(BUILD)}


def step_of(step_id: str, job: str, name: str = BUILD) -> dict[str, Any]:
    """Return the step of a job that has this ``id``."""
    (step,) = (step for step in job_of(job, name)["steps"] if step.get("id") == step_id)
    return step


# Stands in for ``gh api [--paginate] <path> --jq <filter>`` and knows only pull
# request 42. Its labels come in two pages; without ``--paginate`` one is read.
GH = """#!/bin/bash
case "$*" in
  *"/issues/42/labels"*) pages=("$LABELS_1" "$LABELS_2") ;;
  *"/pulls/42/files"*) pages=("$FILES") ;;
  *"/compare/ba5e000...f00d"*) pages=("{\\"files\\": $FILES}") ;;
  *) echo "unexpected call: gh $*" >&2; exit 1 ;;
esac
[[ " $* " == *" --paginate "* ]] || pages=("${pages[0]}")
printf '%s\\n' "${pages[@]}" | jq -rc "${@: -1}"
"""


OPERATORS = {"&&": " and ", "||": " or ", "!": " not "}
FUNCTIONS = {
    "always": lambda: True,
    "cancelled": lambda: False,
    "contains": lambda text, part: part in text,
    "format": lambda text, part: text.replace("{0}", part),
    "startsWith": str.startswith,
    "true": True,
    "false": False,
}


def value_of(expression: str, contexts: dict[str, Any]) -> Any:
    """Work out an expression as GitHub does; what is not set is empty."""

    def read(name: str) -> Any:
        found: Any = contexts
        for part in name.split("."):
            found = found.get(part, {})
        return "" if found == {} else found

    def translate(part: re.Match[str]) -> str:
        if part[0].startswith("'"):
            return part[0]
        return OPERATORS.get(part[0]) or f"read({part[0]!r})"

    names = r"'[^']*'|[\w-]+(?:\.[\w-]+)+(?:\[\d\])?|&&|\|\||!(?!=)"
    source = " ".join(re.sub(names, translate, expression).split())
    return eval(source, {"__builtins__": {}, "read": read, **FUNCTIONS})


def evaluate(text: str, contexts: dict[str, Any]) -> str:
    """Fill in each ``${{ }}`` of a text."""
    return re.sub(r"\$\{\{(.+?)\}\}", lambda found: value_of(found[1], contexts), text)


def condition_of(part: dict[str, Any]) -> str:
    """Return the ``if`` of a job or a step, bare of the ``${{ }}`` it may stand in."""
    return part.get("if", "true").removeprefix("${{").removesuffix("}}")


def run_step(
    step: dict[str, Any],
    directory: Path,
    *,
    labels: Sequence[str] = (),
    files: Sequence[str] = (),
    cwd: Path | None = None,
    **contexts: Any,
) -> tuple[int, dict[str, str], str]:
    """Run a step and return its exit code, its outputs and its log.

    ``contexts`` are those of the workflow run, such as ``github``. ``labels`` and
    ``files`` are what the API answers for pull request 42.
    """
    assert value_of(condition_of(step), contexts), "GitHub would skip this step"
    stub, output = directory / "gh", directory / "output"
    stub.write_text(GH, encoding="utf-8")
    stub.chmod(0o755)
    output.write_text("", encoding="utf-8")
    pipefail = ["-o", "pipefail"] if step.get("shell") == "bash" else []
    done = subprocess.run(
        ["bash", "-e", *pipefail, "-c", step["run"]],
        cwd=cwd or directory,
        env={
            **os.environ,
            "PATH": f"{directory}:{os.environ['PATH']}",
            "GITHUB_OUTPUT": str(output),
            "LABELS_1": json.dumps([{"name": name} for name in labels[1:]]),
            "LABELS_2": json.dumps([{"name": name} for name in labels[:1]]),
            "FILES": json.dumps([{"filename": name} for name in files]),
            **{name: evaluate(text, contexts) for name, text in step["env"].items()},
        },
        capture_output=True,
        text=True,
        check=False,
    )
    lines = output.read_text(encoding="utf-8").splitlines()
    log = done.stdout + done.stderr
    return done.returncode, dict(line.split("=", 1) for line in lines), log


def pull_request(number: str = "42", **details: Any) -> dict[str, Any]:
    """Return the ``github`` context of a run for a pull request."""
    event = {"pull_request": {"number": number, **details}}
    return {"event_name": "pull_request", "event": event}


def queue_entry(name: str = "pr-42-ba5e000", base: str = "ba5e000") -> dict[str, Any]:
    """Return the ``github`` context of a run for an entry of the merge queue.

    The entry holds everything from ``base`` on. Its name gives the last pull
    request and the commit before that one, so the two agree if it holds only one.
    """
    head_ref = f"refs/heads/gh-readonly-queue/master/{name}"
    entry = {"head_ref": head_ref, "base_sha": base, "head_sha": "f00d"}
    return {"event_name": "merge_group", "event": {"merge_group": entry}}


def git(repo: Path, *arguments: str) -> str:
    """Run git in ``repo``, as someone who may commit, and return what it prints."""
    who = ("-c", "user.name=Test", "-c", "user.email=test@example.com")
    command = ["git", "-C", str(repo), *who, *arguments]
    return subprocess.check_output(command, text=True).strip()


# ---- pyproject.toml, judged by what changed in it ----

CLASSIFIER = REPO_ROOT / ".github/scripts/classify_pyproject.py"
PARTS = ("build", "package", "test")


@pytest.mark.parametrize(
    ("key", "relevant_for"),
    [
        ("build-system.requires", ["build"]),
        ("tool.cibuildwheel.skip", ["build"]),
        ("tool.meson-python.args.setup", ["build"]),
        ("project.dependencies", ["package"]),
        ("project.requires-python", ["package"]),
        ("project.scripts.suews-new", ["package"]),
        ("project.optional-dependencies.dev", ["package"]),
        ("tool.pytest.ini_options.timeout", ["test"]),
        ("project.description", []),
        ("tool.coverage.report.precision", []),
        ("tool.ruff.line-length", []),
    ],
)
def test_what_a_setting_in_pyproject_is_relevant_for(
    key: str, relevant_for: list[str]
) -> None:
    spec = importlib.util.spec_from_file_location("classify_pyproject", CLASSIFIER)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    base = tomllib.loads((REPO_ROOT / "pyproject.toml").read_text(encoding="utf-8"))
    head = deepcopy(base)
    *tables, setting = key.split(".")
    table = head
    for name in tables:
        table = table.setdefault(name, {})
    table[setting] = "changed"

    result = module.classify_pyproject(base, head)

    assert [
        part for part in PARTS if getattr(result, f"{part}_relevant")
    ] == relevant_for


@pytest.mark.parametrize("base", ["known", "unknown", "not given"])
def test_without_a_base_to_compare_with_everything_is_relevant(
    tmp_path: Path, base: str
) -> None:
    git(tmp_path, "init", "--quiet")
    settings = tmp_path / "pyproject.toml"
    settings.write_text("[tool.pytest.ini_options]\ntimeout = 1\n", encoding="utf-8")
    git(tmp_path, "add", "pyproject.toml")
    git(tmp_path, "commit", "--quiet", "--message", "base")
    commit = git(tmp_path, "rev-parse", "HEAD")
    settings.write_text("[tool.pytest.ini_options]\ntimeout = 2\n", encoding="utf-8")

    output = tmp_path / "output"
    given = {"known": commit, "unknown": "0" * 40, "not given": ""}[base]
    subprocess.run(
        [sys.executable, str(CLASSIFIER)],
        cwd=tmp_path,
        env={**os.environ, "BASE_SHA": given, "GITHUB_OUTPUT": str(output)},
        check=True,
    )

    relevant = {"test"} if base == "known" else set(PARTS)
    assert output.read_text(encoding="utf-8").splitlines() == [
        f"{part}_relevant={str(part in relevant).lower()}" for part in PARTS
    ]


# ---- From changed files to jobs ----


PATH_FILTERS = (REPO_ROOT / ".github/path-filters.yml").read_text(encoding="utf-8")
PATTERNS = yaml.safe_load(PATH_FILTERS)


@cache
def regex_of(pattern: str) -> re.Pattern[str]:
    """Return the regular expression that a glob of a path filter stands for."""
    globs = {"**/": "(?:.*/)?", "**": ".*", "*": "[^/]*"}
    parts = re.split(r"(\*\*/|\*\*|\*)", pattern)
    return re.compile("".join(globs.get(part, re.escape(part)) for part in parts))


def matches(path: str, pattern: str) -> bool:
    """Whether a changed file matches a glob of a path filter or of a trigger."""
    return regex_of(pattern).fullmatch(path) is not None


def filters_for(path: str) -> set[str]:
    """Return the names of the path filters that a changed file matches."""
    return {
        name
        for name, patterns in PATTERNS.items()
        if any(matches(path, pattern) for pattern in patterns)
    }


@pytest.mark.parametrize(
    ("path", "filters"),
    [
        ("docs/source/index.rst", {"docs"}),
        ("src/supy/suews_sim.py", {"python", "encoding_audit"}),
        ("src/supy/data_model/core/site.py", {"python", "docs", "encoding_audit"}),
        ("src/supy/util/_atm.py", {"util", "encoding_audit"}),
        ("mcp/README.md", {"python"}),
        ("test/fixtures/w16_most.csv", {"tests"}),
        ("get_ver_git.py", {"build", "docs", "encoding_audit"}),
        ("pyproject.toml", {"pyproject", "dependency_audit", "docs"}),
        (
            "src/suews/src/suews_phys_ohm.f95",
            {"fortran", "fortran_uninit", "rust_capi_observer", "rust_test"},
        ),
        # Three that no filter named before gh#2094.
        (
            "src/suews_bridge/bridge-manifest.json",
            {"rust", "rust_test", "rust_clippy", "rust_capi_observer"},
        ),
        ("scripts/lint/check_schema_version_bump.py", {"ci", "encoding_audit"}),
        (
            "scripts/security/audit_python_startup.py",
            {"ci", "dependency_audit", "encoding_audit"},
        ),
    ],
)
def test_the_path_filters_that_a_changed_file_matches(
    path: str, filters: set[str]
) -> None:
    assert filters_for(path) == filters


@pytest.mark.parametrize(
    "name",
    # The last one is started by hand, but test_core_guard.py reads it.
    [*sorted(WORKFLOWS_OF_A_RUN), "ci-metrics-overhead.yml"],
)
def test_a_change_to_one_of_its_workflows_starts_the_build(name: str) -> None:
    assert "ci" in filters_for(f".github/workflows/{name}")


def test_a_change_to_what_is_built_or_run_starts_the_build() -> None:
    """A file that no filter names is merged without having been built or tested."""
    places = ["src", "mcp", "scripts/lint", "scripts/security", "scripts/suews"]
    places += [".github/actions", ".github/scripts", ".github/ci-metrics-needs.json"]
    places += [".github/path-filters.yml", "Makefile", "get_ver_git.py"]
    places += ["meson.build", "meson_options.txt"]
    env = step_of("decide", "detect-changes")["env"]
    lead_to_a_build = {
        variable.removeprefix("FILTER_").lower()
        for variable in env
        if variable.startswith("FILTER_")
    }
    unnamed = {
        "/".join(path.split("/")[:3])
        for path in git(REPO_ROOT, "ls-files", *places).splitlines()
        if not lead_to_a_build & filters_for(path)
    }
    assert unnamed == {
        *("src/suews/bin", "src/suews/mod", "src/suews/test"),
        *(f"src/suews_bridge/{name}" for name in (".gitignore", "README.md")),
        "src/suews_bridge/pyproject.toml",
        # "Rust test" runs for these, in a workflow of its own.
        *(f"src/suews_bridge/{name}" for name in ("tests", "test_observer")),
    }


def test_no_path_filter_leaves_files_out() -> None:
    """Patterns are joined by "or", so ``!a`` would match every file but ``a``."""
    assert not re.search(r"-\s+[\'\"]?!", PATH_FILTERS)


@runs_steps
def test_what_a_change_builds_and_tests(tmp_path: Path) -> None:
    """Any watched path needs a build; three kinds are also passed on by name."""
    step = step_of("decide", "detect-changes")
    # The parts of pyproject.toml that changed count like the paths they configure.
    passed_on = {
        "FILTER_BUILD": "build-changed",
        "BUILD_RELEVANT": "build-changed",
        "FILTER_PYTHON": "python-changed",
        "PACKAGE_RELEVANT": "python-changed",
        "FILTER_TESTS": "tests-changed",
        "TEST_RELEVANT": "tests-changed",
    }
    others = {"FILTER_FORTRAN", "FILTER_RUST", "FILTER_UTIL", "FILTER_CI"}
    assert set(step["env"]) == {*passed_on, *others}

    for changed in (None, *step["env"]):
        env = {name: str(name == changed).lower() for name in step["env"]}
        code, outputs, log = run_step({**step, "env": env}, tmp_path)
        assert code == 0, log
        assert {name for name, value in outputs.items() if value == "true"} == (
            {"needs-build", passed_on.get(changed, "needs-build")} if changed else set()
        )
    assert outputs.keys() == {"needs-build", *passed_on.values()}


def test_each_path_filter_is_passed_on_under_its_own_name() -> None:
    """It reaches the build decision and the later jobs unswapped."""
    decided = {"needs-build", "build-changed", "python-changed", "tests-changed"}
    decision = step_of("decide", "detect-changes")["env"]
    for name, source in {**job_of("detect-changes")["outputs"], **decision}.items():
        if name in decided:
            expected = f"steps.decide.outputs.{name}"
        elif name.endswith("_RELEVANT"):
            expected = f"steps.classify-pyproject.outputs.{name.lower()} || 'false'"
        else:
            path_filter = name.lower().replace("-", "_")
            path_filter = path_filter.removeprefix("filter_").removesuffix("_changed")
            expected = f"steps.filter.outputs.{path_filter}"
        assert source == f"${{{{ {expected} }}}}"
    classify = step_of("classify-pyproject", "detect-changes")
    assert classify["if"] == "steps.filter.outputs.pyproject == 'true'"


def test_what_a_job_hands_on_keeps_its_name() -> None:
    """Another one that exists could choose fewer tests, and nothing would show it."""
    for name in (BUILD, WHEELS, SOURCE_LANE):
        for job_id, job in workflow(name)["jobs"].items():
            for output, source in job.get("outputs", {}).items():
                if job_id != "detect-changes" and output != "physics_change":
                    assert re.search(rf"\bsteps\.[\w-]+\.outputs\.{output}\b", source)
            for step in job.get("steps", ()):
                for variable, source in step.get("env", {}).items():
                    if variable.endswith(("_CHANGED", "_FILES")):
                        output = variable.lower().replace("_", "-")
                        assert f"needs.detect-changes.outputs.{output}" in source


def test_a_value_that_was_handed_on_comes_before_its_replacement() -> None:
    """``given || 'false'`` is what was given; ``given && 'false'`` is always false."""
    value = r"(?:[\w.-]+|'[^']*')"
    chains = [
        chain
        for name in WORKFLOWS_OF_A_RUN
        for chain in re.findall(
            rf"\${{{{ ({value}(?: (?:\|\||&&) {value})+) }}}}",
            (WORKFLOWS / name).read_text(encoding="utf-8"),
        )
    ]
    assert "needs.detect-changes.outputs.fortran-changed || 'false'" in chains
    assert not [chain for chain in chains if "&&" in chain]


def test_leaving_draft_does_not_repeat_the_tests_of_a_pull_request() -> None:
    """A draft has run what a ready one runs, and a new label alone starts no run."""
    types = workflow(BUILD)["on"]["pull_request"]["types"]
    assert set(types) == {"opened", "synchronize", "reopened"}


# ---- Checks that have a workflow of their own and that the merge queue runs too ----

AUDITS = {
    job_id: Path(job["uses"]).name
    for job_id, job in workflow(BUILD)["jobs"].items()
    if "uses" in job and "pull_request" in workflow(Path(job["uses"]).name)["on"]
}


def test_the_build_workflow_calls_every_audit() -> None:
    assert set(AUDITS.values()) == {
        path.name
        for path in WORKFLOWS.glob("*.yml")
        if {"pull_request", "workflow_call"} <= set(workflow(path.name)["on"])
    }


@pytest.mark.parametrize("job_id", AUDITS)
def test_an_audit_runs_for_a_pull_request_and_in_the_merge_queue(job_id: str) -> None:
    job, audit = job_of(job_id), workflow(AUDITS[job_id])
    paths = (audit["on"]["pull_request"] or {}).get("paths")
    for event in ("pull_request", "merge_group"):
        one = {**NOTHING_CHANGED, f"{job_id.replace('_', '-')}-changed": "true"}
        assert job_id in jobs_started(event, outputs=one)
        others = jobs_started(event, outputs=NOTHING_CHANGED)
        assert (job_id in others) == (not paths)
    if paths:
        # What starts its own workflow is watched here too, and so is the wiring.
        wiring = [f".github/workflows/{BUILD}", ".github/path-filters.yml"]
        for pattern in [*paths, *wiring]:
            for example in {pattern.replace("**", "a/b"), pattern.replace("*", "a")}:
                assert job_id in filters_for(example), pattern

    assert job_id in job_of("pr-gate")["needs"]
    assert "merge_group" not in audit["on"]  # it would run twice there
    given = dict(job["with"])
    assert given.keys() == audit["on"]["workflow_call"]["inputs"].keys()
    # An audit that compares a revision with itself finds nothing and passes.
    assert given.pop("head_sha") == (
        "${{ github.event.merge_group.head_sha || github.sha }}"
    )
    assert given.pop("base_sha", BASE_SHA) == BASE_SHA
    # A called workflow has only the permissions that its caller grants.
    granted = job.get("permissions", workflow(BUILD)["permissions"])
    assert audit["permissions"].items() <= granted.items()


@pytest.mark.parametrize(
    "path",
    [
        "test/fixtures/bridge/sample_resolved.yml",
        "test/fixtures/bridge/stebbs_resolved.yml",
        "src/supy/data_model/output/version.py",
        "src/supy/data_model/output/artefacts/2.0.0/catalogue.json",
    ],
)
def test_the_rust_observer_runs_when_only_its_input_data_changes(path: str) -> None:
    observer = workflow("rust-capi-observer.yml")
    paths = observer["on"]["pull_request"]["paths"]
    assert any(matches(path, pattern) for pattern in paths)


def test_a_called_workflow_does_not_cancel_its_own_other_run() -> None:
    """A pull request runs an audit both ways; ``github.workflow`` tells them apart."""
    groups = {
        path.name: workflow(path.name)["concurrency"]["group"]
        for path in WORKFLOWS.glob("*.yml")
        if "workflow_call" in workflow(path.name)["on"]
        and "concurrency" in workflow(path.name)
    }
    assert groups
    for name, group in groups.items():
        assert "${{ github.workflow }}" in group, name


def test_only_the_gate_its_reports_and_publishing_outlive_a_cancelled_run() -> None:
    """A newer push cancels the run; a job that goes on keeps the new one waiting."""
    outlive = {
        key
        for name in WORKFLOWS_OF_A_RUN
        for key, job in workflow(name)["jobs"].items()
        if "always()" in condition_of(job)
    }
    assert outlive == {
        "check_physics_label",
        "pr-gate",
        "ci_observability",
        "deploy_testpypi",
        "deploy_pypi",
        "create_github_release",
    }


# ---- What each event starts ----

LINUX = ("ubuntu-latest", "manylinux", "x86_64")
NOTHING_CHANGED = dict.fromkeys(job_of("detect-changes")["outputs"], "false")


def outcome(
    name: str, contexts: dict[str, Any], outputs: dict[str, str], failed: str
) -> dict[str, dict[str, Any]]:
    """Return the result and the outputs of each job of a workflow, as GitHub runs it.

    Unless its condition calls ``always()`` or ``cancelled()``, a job starts only
    after the success of all jobs before it: those it needs, those that they need and
    so on. A job that is skipped hands on nothing.
    """
    jobs, done, before = workflow(name)["jobs"], {}, {}
    needs = {key: job.get("needs", []) for key, job in jobs.items()}
    needs = {key: [one] if isinstance(one, str) else one for key, one in needs.items()}
    for key in TopologicalSorter(needs).static_order():
        before[key] = set(needs[key]).union(*(before[one] for one in needs[key]))
        needed = {one: done[one] for one in needs[key]}
        condition = condition_of(jobs[key])
        starts = value_of(condition, {**contexts, "needs": needed})
        if not re.search(r"\b(always|cancelled)\(\)", condition):
            starts = starts and all(done[j]["result"] == "success" for j in before[key])
        if not starts:
            done[key] = {"result": "skipped", "outputs": {}}
            continue
        done[key] = {
            "result": "failure" if key == failed else "success",
            "outputs": {
                output: outputs.get(output, json.dumps(LINUX))
                for output in jobs[key].get("outputs", ())
            },
        }
    return done


def jobs_started(
    event: str,
    ref: str = "refs/heads/master",
    *,
    inputs: dict[str, Any] | None = None,
    outputs: dict[str, str] | None = None,
    failed: str = "",
) -> set[str]:
    """Return the jobs that an event starts, with those that test the Linux wheel.

    ``outputs`` is what jobs hand on, where it is not what a change to every kind of
    file gives. ``failed`` names a job of the build workflow that fails. Every lane is
    taken to be planned for Linux, also ``abi3_smoke``, which the merge queue plans for
    no platform: ``test_determine_matrix.py`` tests the platforms that an event gets.
    """
    given = {**dict.fromkeys(NOTHING_CHANGED, "true"), "on-master": "true"}
    given |= {"test_tier": FULL, "effective_split_tests": "true", **(outputs or {})}
    contexts = {
        "github": {"event_name": event, "ref": ref},
        "inputs": inputs or {},
        "matrix": {f"buildplat[{index}]": part for index, part in enumerate(LINUX)},
    }
    done = outcome(BUILD, contexts, given, failed)
    if done["build_wheels"]["result"] != "skipped":
        contexts["inputs"] = {
            key: value_of(text[3:-2], {**contexts, "needs": done})
            for key, text in job_of("build_wheels")["with"].items()
            if key.startswith(("run_", "split_tests", "test_tier"))
        }
        done |= outcome(WHEELS, contexts, given, failed)
    return {key for key, job in done.items() if job["result"] != "skipped"}


ALWAYS = {"determine_matrix", "tooling", "unit", "build_mcp", "build_wheels"}
ALWAYS |= {"layout", "build", "native_tests", "os_compat_tests", "abi3_smoke_tests"}
SPLIT = {"fortran_probes", "physics"}  # elsewhere the wheel job runs these tests
OLDEST = {"lowest_direct_deps", "lowest_direct_deps_guard"}
COVERAGE = {"python_coverage", "python_coverage_combine"}
GATE = {"detect-changes", "check_test_markers", "check_physics_label", *AUDITS}
GATE |= {"core_guard", "pr-gate", "ci_observability", *SPLIT, *OLDEST}
RELEASE = "refs/tags/2026.6.5"


@pytest.mark.parametrize(
    ("event", "ref", "jobs"),
    [
        ("pull_request", "refs/pull/42/merge", {*GATE, "post-ci-summary"}),
        ("merge_group", "refs/heads/gh-readonly-queue/master/pr-42-ba5e000", GATE),
        (
            "schedule",
            "refs/heads/master",
            {
                *("create_nightly_tag", "deploy_testpypi", "build_wheels_checked"),
                *("check_test_markers", "cost_markers", "tolerance_spread"),
                *("rss_growth", *OLDEST, *COVERAGE),
            },
        ),
        ("push", f"{RELEASE}.dev0", {"verify-release-tag", "deploy_testpypi"}),
        (
            "push",
            RELEASE,
            {"verify-release-tag", "deploy_pypi", "create_github_release"},
        ),
        ("workflow_dispatch", "refs/heads/master", {"check_test_markers"}),
    ],
)
def test_which_jobs_an_event_starts(event: str, ref: str, jobs: set[str]) -> None:
    """One that a wrong condition leaves out is only shown as skipped."""
    assert jobs_started(event, ref) == ALWAYS | jobs


@pytest.mark.parametrize(
    ("inputs", "jobs"),
    [
        ({"pr_api_lane": True}, {"core_guard", *SPLIT}),
        ({"lowest_direct_deps": True}, OLDEST),
        ({"python_coverage": True}, COVERAGE),
        ({"cost_markers": True}, {"cost_markers"}),
        ({"rss_growth": True}, {"rss_growth"}),
        ({"tolerance_spread": True}, {"tolerance_spread"}),
        ({"deploy_target": "testpypi"}, {"deploy_testpypi"}),
    ],
)
def test_what_a_manual_run_can_ask_for(inputs: dict[str, Any], jobs: set[str]) -> None:
    asked = jobs_started("workflow_dispatch", inputs=inputs)
    assert asked - jobs_started("workflow_dispatch") == jobs


def test_a_change_that_needs_no_build_starts_the_tooling_tests_and_checks() -> None:
    """Many tooling tests read files that start no build, such as ``docs/``."""
    queued = jobs_started("merge_group", outputs=NOTHING_CHANGED)
    assert queued == {
        *("detect-changes", "determine_matrix", "tooling"),
        *("check_test_markers", "check_physics_label", "pr-gate", "ci_observability"),
        *("schema_version_audit", "data_interface_audit"),
    }
    changed = jobs_started("pull_request", outputs=NOTHING_CHANGED)
    assert changed == {*queued, "post-ci-summary"}
    # The label asks for all physics tests, whatever has changed.
    label = {**NOTHING_CHANGED, "physics_change": "true"}
    labelled = jobs_started("pull_request", outputs=label)
    assert labelled - changed == {*ALWAYS, *SPLIT, "core_guard"} - changed


def test_a_failed_job_stops_the_release_and_not_the_gate() -> None:
    published = {"deploy_pypi", "create_github_release"}
    for failed in ("tooling", "unit", "build_wheels", "build_mcp"):
        assert not published & jobs_started("push", RELEASE, failed=failed)
        assert "deploy_testpypi" not in jobs_started("schedule", failed=failed)
    for failed in job_of("pr-gate")["needs"]:
        assert "pr-gate" in jobs_started("pull_request", failed=failed)
    # A tag beside master is not even built.
    beside = jobs_started("push", RELEASE, outputs={"on-master": "false"})
    assert beside == {"verify-release-tag", "determine_matrix"}


# ---- Labels, read from the API when the step runs ----


@runs_steps
@pytest.mark.parametrize(
    ("step_id", "job", "name", "label", "for_several"),
    [
        ("physics-label", "determine_matrix", BUILD, "0-physics:change", "true"),
        ("physics-label", "determine_matrix", BUILD, "0-numerics:change", "true"),
        (
            "bypass",
            "check-schema-bump",
            "schema-version-audit.yml",
            "0-ci:schema-audit-ok",
            "false",
        ),
        (
            "bypass",
            "check-encoding",
            "encoding-audit.yml",
            "0-ci:encoding-audit-ok",
            "false",
        ),
        ("bypass", "clippy", "rust-clippy.yml", "0-ci:clippy-ok", "false"),
    ],
)
def test_a_label_counts_only_for_the_pull_request_that_carries_it(
    tmp_path: Path, step_id: str, job: str, name: str, label: str, for_several: str
) -> None:
    """A queue entry with several pull requests gets all physics tests and audits."""
    step = step_of(step_id, job, name)

    def answer(github: dict[str, Any], *labels: str) -> str:
        code, outputs, log = run_step(step, tmp_path, labels=labels, github=github)
        assert code == 0, log
        (value,) = outputs.values()
        return value

    for one in (pull_request(), queue_entry()):
        assert answer(one, label, "1-bug") == "true"
        assert answer(one, "1-bug") == "false"
    for several in (queue_entry("pr-42-a11ce41"), queue_entry("batch-deadbeef")):
        assert answer(several, label) == answer(several) == for_several

    # A call that fails does not read as "no such label".
    code, outputs, _ = run_step(step, tmp_path, github=pull_request("43"))
    assert code and not outputs


@pytest.mark.parametrize(
    "name", ["schema-version-audit.yml", "encoding-audit.yml", "rust-clippy.yml"]
)
def test_an_audit_runs_again_when_the_label_that_excuses_it_changes(name: str) -> None:
    types = workflow(name)["on"]["pull_request"]["types"]
    assert {"opened", "synchronize", "reopened", "labeled", "unlabeled"} == set(types)


@runs_steps
def test_the_full_matrix_label_is_read_when_the_run_starts(tmp_path: Path) -> None:
    """So it counts for a run that is started again after the label was added."""
    step = step_of("full-matrix-label", "determine_matrix")
    for labels, found in (
        (["0-ci:full-matrix", "1-bug"], "true"),
        (["1-bug"], "false"),
    ):
        code, outputs, log = run_step(
            step, tmp_path, labels=labels, github=pull_request()
        )
        assert (code, outputs) == (0, {"found": found}), log
    code, outputs, _ = run_step(step, tmp_path, github=pull_request("43"))
    assert code and not outputs


@pytest.mark.parametrize("found", ["true", "false"])
def test_a_label_reaches_the_choice_of_tests(found: str) -> None:
    """Read under a wrong name it is empty, and the pull request gets fewer tests."""
    plan = step_of("set-matrix", "determine_matrix")["env"]
    handed_on = job_of("determine_matrix")["outputs"]["physics_change"]
    for step_id, sources in (
        ("physics-label", {plan["PHYSICS_CHANGE"], handed_on}),
        ("full-matrix-label", {plan["FULL_MATRIX"]}),
    ):
        contexts = {"steps": {step_id: {"outputs": {"found": found}}}}
        assert {evaluate(source, contexts) for source in sources} == {found}


@pytest.mark.parametrize(
    ("job", "name"),
    [
        ("check-schema-bump", "schema-version-audit.yml"),
        ("check-encoding", "encoding-audit.yml"),
        ("clippy", "rust-clippy.yml"),
    ],
)
def test_only_its_label_excuses_an_audit_from_a_step(job: str, name: str) -> None:
    """An audit without one of its steps would pass whatever it is given."""
    steps = job_of(job, name)["steps"]
    later = steps[steps.index(step_of("bypass", job, name)) + 1 :]
    for excused in ("true", "false"):
        contexts = {"steps": {"bypass": {"outputs": {"bypass": excused}}}}
        assert {value_of(step["if"], contexts) for step in later} == {
            excused == "false"
        }


# ---- What an audit compares a pull request with ----


@runs_steps
@pytest.mark.parametrize(
    ("job", "name"),
    [
        ("check-schema-bump", "schema-version-audit.yml"),
        ("check-interface-version-history", "data-interface-version-audit.yml"),
    ],
)
def test_a_pull_request_is_compared_with_the_commit_it_is_merged_into(
    tmp_path: Path, job: str, name: str
) -> None:
    """The event may still name an older commit of master.

    What master has changed since would then count as part of the pull request, and a
    version bump among it would excuse the pull request from its own.
    """

    def commit(message: str, *command: str) -> str:
        git(tmp_path, *command, "--quiet", "--message", message)
        return git(tmp_path, "rev-parse", "HEAD")

    git(tmp_path, "init", "--quiet", "--initial-branch=master")
    old_base = commit("old base", "commit", "--allow-empty")
    git(tmp_path, "switch", "--quiet", "--create", "pull-request")
    head = commit("head", "commit", "--allow-empty")
    git(tmp_path, "switch", "--quiet", "master")
    master = commit("new base", "commit", "--allow-empty")
    merge = commit("GitHub's merge", "merge", "--no-ff", "pull-request")

    def base(github: dict[str, Any]) -> str | None:
        step = step_of("base", job, name)
        code, outputs, _ = run_step(step, tmp_path, github=github)
        return None if code else outputs["ref"]

    event = {"base": {"sha": old_base, "ref": "master"}}
    assert base(pull_request(head={"sha": head}, **event)) == master
    # A branch that ends in a merge of its own is not GitHub's merge.
    assert base(pull_request(head={"sha": merge}, **event)) == old_base
    assert base(queue_entry(base=old_base)) == old_base
    assert base({"event_name": "merge_group", "event": {}}) is None


# ---- Changes to the physics, or to its stored results, need a label ----

STORED = "test/fixtures/data_test/sample_output_2012-07.csv"
SOURCE = "src/suews/src/suews_phys_ohm.f95"
OTHER = "test/fixtures/data_test/stebbs_test/sample_config.yml"
PHYSICS, NUMERICS = "0-physics:change", "0-numerics:change"
DRAFT, SEVERAL = pull_request(draft="true"), queue_entry("pr-42-a11ce41")
FULL, CORE = "physics-full", "physics-core"


@runs_steps
@pytest.mark.parametrize(
    ("labels", "files", "tier", "github", "passes", "says"),
    [
        ([], [OTHER], CORE, pull_request(), True, "[OK] No reference outputs"),
        ([], [OTHER, STORED], CORE, pull_request(), False, "changes stored reference"),
        ([], [OTHER, STORED], FULL, queue_entry(), False, "changes stored reference"),
        ([PHYSICS], [STORED], FULL, pull_request(), True, "carry #42: 0-physics"),
        ([NUMERICS], [STORED], FULL, queue_entry(), True, "carry #42: 0-numerics"),
        ([PHYSICS, NUMERICS], [STORED], FULL, pull_request(), False, "carries both"),
        # The source may change without a change of results, so this only warns.
        ([], [SOURCE], CORE, pull_request(), True, "::warning::PR #42 touches physics"),
        # The label came after the tests of this run were chosen. A draft cannot
        # wait for a later run either: leaving draft starts none.
        ([PHYSICS], [OTHER], CORE, pull_request(), False, "Re-run all jobs"),
        ([PHYSICS], [OTHER], CORE, DRAFT, False, "Re-run all jobs"),
        # The last of several pull requests does not answer for the others.
        ([], [STORED], FULL, SEVERAL, True, "[OK] Multi-PR"),
        ([], [STORED], CORE, SEVERAL, False, "requires test_tier=physics-full"),
        ([], [OTHER], "", pull_request(), False, "determine_matrix did not succeed"),
    ],
)
def test_changed_physics_results_need_a_label_and_all_physics_tests(
    tmp_path: Path,
    labels: list[str],
    files: list[str],
    tier: str,
    github: dict[str, Any],
    passes: bool,
    says: str,
) -> None:
    (step,) = job_of("check_physics_label")["steps"]
    plan = {"result": "success" if tier else "failure", "outputs": {"test_tier": tier}}

    code, _, log = run_step(
        step,
        tmp_path,
        labels=labels,
        files=files,
        github=github,
        needs={"determine_matrix": plan},
    )

    assert (code == 0) == passes, log
    assert says in log


def test_which_stored_results_are_guarded() -> None:
    """The outputs that tests compare with, and not the inputs beside them."""
    (step,) = job_of("check_physics_label")["steps"]
    (guarded,) = re.findall(r"ref_regex='(.+)'", step["run"])
    paths = [
        path.relative_to(REPO_ROOT).as_posix()
        for path in (REPO_ROOT / "test/fixtures").rglob("*")
    ]
    assert {path for path in paths if re.fullmatch(guarded, path)} == {
        "test/fixtures/w16_most.csv",
        "test/fixtures/data_test/provenance.json",
        "test/fixtures/data_test/stebbs_test/sample_output_stebbs.csv",
        *(
            f"test/fixtures/data_test/sample_output_2012-{month:02}.csv"
            for month in range(1, 13)
        ),
        "test/fixtures/ehc_reference/provenance.json",
        "test/fixtures/ehc_reference/ehc_facets.csv",
        "test/fixtures/ehc_reference/ehc_slab.csv",
    }


# ---- The lanes that test a platform's wheel ----


@pytest.mark.parametrize("lane", ["native", "os_compat", "abi3_smoke"])
def test_a_wheel_lane_runs_on_the_platforms_that_were_chosen_for_it(lane: str) -> None:
    given = job_of("build_wheels")["with"]
    switch = given["run_native_tests" if lane == "native" else f"run_{lane}"]
    assert switch.startswith("${{ needs.build_mcp.result == 'success' && ")
    assert f"contains(needs.determine_matrix.outputs.{lane}_buildplat" in switch
    # Without the quotes, a label is also found as a part of another.
    assert "format('\"{0}\"', matrix.buildplat[0]))" in switch

    passed_on = job_of(f"{lane}_tests", WHEELS)["with"]
    assert passed_on["install_mcp"] is True
    assert passed_on["serial_platforms"] == "${{ inputs.serial_platforms }}"
    assert passed_on["test_tier"] == "${{ inputs.lane_test_tier || inputs.test_tier }}"
    assert given["serial_platforms"] == (
        "${{ inputs.api_serial_platforms || vars.SUEWS_API_SERIAL_PLATFORMS || '' }}"
    )


@pytest.mark.parametrize(
    ("event", "pr_api_lane", "shards"),
    [
        ("pull_request", "", {"manylinux": 2, "win": 3, "macosx": 1}),
        ("merge_group", "", {"manylinux": 2, "win": 3, "macosx": 1}),
        ("workflow_dispatch", True, {"manylinux": 2, "win": 3, "macosx": 1}),
        ("workflow_dispatch", False, {"manylinux": 1, "win": 1, "macosx": 1}),
        ("schedule", "", {"manylinux": 1, "win": 1, "macosx": 1}),
        ("push", "", {"manylinux": 1, "win": 1, "macosx": 1}),
    ],
)
def test_in_how_many_parts_the_native_tests_of_a_platform_run(
    event: str, pr_api_lane: bool | str, shards: dict[str, int]
) -> None:
    """Somebody waits for a pull request and the queue; nobody does for the nightly."""
    given = job_of("build_wheels")["with"]["native_shards"]
    found = {
        platform: value_of(
            given.removeprefix("${{").removesuffix("}}"),
            {
                "github": {"event_name": event},
                "inputs": {"pr_api_lane": pr_api_lane},
                "matrix": {"buildplat[1]": platform},
            },
        )
        for platform in shards
    }
    assert found == shards


@runs_steps
def test_the_windows_lanes_keep_their_tier_in_the_merge_queue(tmp_path: Path) -> None:
    """There the Windows wheel job runs only the smoke tests in its build step.

    The lanes beside it must not shrink with it: most os_compat tests are no smoke
    tests, and Linux does not run them.
    """
    given = job_of("build_wheels")["with"]
    tier = "needs.determine_matrix.outputs.test_tier"
    assert given["test_tier"] == (
        "${{ github.event_name == 'merge_group' && matrix.buildplat[1] == 'win' "
        f"&& 'smoke' || {tier} }}}}"
    )
    assert given["lane_test_tier"] == f"${{{{ {tier} }}}}"

    step = step_of("layout", "layout", WHEELS)
    assert step["env"]["TIER"] == "${{ inputs.test_tier }}"
    assert step["env"]["LANE_TIER"] == "${{ inputs.lane_test_tier }}"
    env = {
        "TIER": "smoke",
        "LANE_TIER": FULL,
        "FULL_PYTHON": "cp312",
        "SPLIT_TESTS": "false",
        "PHYSICS_SHARDS": "2",
        "NATIVE_SHARDS": "1",
        "ABI3_SMOKE_PYTHON": "[]",
        "RUN_OS_COMPAT": "true",
    }
    assert env.keys() == step["env"].keys()
    code, outputs, log = run_step({**step, "env": env}, tmp_path, cwd=REPO_ROOT)
    assert code == 0, log
    for cells in ("native_cells", "os_compat_cells"):
        assert [cell["tier"] for cell in json.loads(outputs[cells])] == [FULL]


@runs_steps
@pytest.mark.parametrize(
    ("lane", "platform", "serial", "workers"),
    [
        ("native", "manylinux", "", 4),
        ("native", "macosx", "win", 2),
        ("os_compat", "win", "macosx", 4),
        ("os_compat", "win", "macosx, win", 1),
        ("abi3_smoke", "manylinux", "", 1),
    ],
)
def test_how_many_processes_test_a_wheel(
    tmp_path: Path, lane: str, platform: str, serial: str, workers: int
) -> None:
    """Measured in #1786; ``serial_platforms`` is there to turn them off."""
    code, outputs, log = run_step(
        step_of("workers", "wheel_lane", WHEEL_LANE),
        tmp_path,
        matrix={"buildplat[1]": platform, "cell": {"lane": lane}},
        inputs={"serial_platforms": serial},
    )
    assert (code, outputs["count"]) == (0, str(workers)), log
    assert outputs["xdist_args"] == (
        f"-n {workers} --dist worksteal" if workers > 1 else ""
    )


@pytest.mark.parametrize(
    ("python", "arch", "profile", "exact"),
    [
        ("cp312", "x86_64", "release", "1"),
        ("cp313", "x86_64", "release", "0"),
        ("cp312", "aarch64", "release", "0"),
        ("cp312", "x86_64", "checked", "0"),
    ],
)
def test_one_wheel_must_match_the_stored_results_exactly(
    python: str, arch: str, profile: str, exact: str
) -> None:
    """Other builds may skip that comparison, so no job fails when all of them do."""
    contexts = {
        "matrix": {"python": python, "buildplat[2]": arch},
        "inputs": {"python": python, "buildplat_arch": arch, "build_profile": profile},
    }
    action = REPO_ROOT / ".github/actions/build-suews/action.yml"
    for place in (WORKFLOWS / WHEELS, action):
        text = place.read_text(encoding="utf-8")
        (setting,) = re.findall(r"SUEWS_REFERENCE_LANE[:=] ?(\$\{\{.+\}\})", text)
        assert evaluate(setting, contexts) == exact


def test_a_wheel_lane_expands_no_array_that_may_be_empty() -> None:
    """The Bash 3.2 of macOS stops at ``"${ARRAY[@]}"`` then, as an unset variable."""
    for step in job_of("wheel_lane", WHEEL_LANE)["steps"]:
        assert not re.search(r'(?<!\+)"\$\{\w+\[@\]\}"', step.get("run", ""))


# ---- Steps that only report ----


def test_each_lint_runs_after_a_failed_one_and_can_fail_the_job() -> None:
    job = job_of("check_test_markers")
    lints = [step for step in job["steps"] if "run" in step]
    assert [step["run"] for step in lints] == [
        "python scripts/lint/check_test_markers.py",
        "python scripts/lint/check_packaged_data_paths.py",
        "python scripts/lint/check_saved_fortran_locals.py",
        "python scripts/lint/check_fortran_literals.py",
        "python scripts/lint/check_python_literals.py",
        "python scripts/lint/check_rust_optional_reads.py",
    ]
    assert [step.get("if") for step in lints[1:]] == ["always()"] * (len(lints) - 1)


def test_only_what_records_or_advises_may_fail_without_notice() -> None:
    """The merge gate and the release take ``continue-on-error`` for a success."""
    unnoticed = {
        (job_id, step.get("name"))
        for name in WORKFLOWS_OF_A_RUN
        for job_id, job in workflow(name)["jobs"].items()
        for step in ({**job, "name": None}, *job.get("steps", ()))
        if "continue-on-error" in step
    }
    assert unnoticed == {
        ("rss_growth", None),
        ("cost_markers", None),
        ("cost_markers", "Download the test records of about a week ago"),
        ("python_coverage", None),
        ("python_coverage_combine", None),
        ("measure", None),  # of the tolerance spread
        ("audit", "Audit declared dependencies (advisory)"),
        ("zizmor", None),
        # The gate itself reports a result marker that is not there.
        ("pr-gate", "Download lowest-direct dependency result marker"),
    }


def test_what_a_run_recorded_is_kept_when_its_tests_fail() -> None:
    """A condition that names neither function asks for the success of all before."""
    only_after_success = {
        (job_id, step["name"])
        for name in WORKFLOWS_OF_A_RUN
        for job_id, job in workflow(name)["jobs"].items()
        for step in job.get("steps", ())
        if "upload-artifact" in step.get("uses", "")
        and not re.search(r"\b(always|cancelled)\(\)", condition_of(step))
    }
    assert only_after_success == {
        ("build_mcp", "Upload MCP distribution"),
        ("fortran_probes", "Upload the Fortran probe libraries"),
        ("lowest_direct_deps", "Upload lowest-direct dependency result marker"),
        ("ci_observability", "Upload workflow CI metrics"),
    }


# ---- Mistakes that no message shows ----

BUILD_ACTION = REPO_ROOT / ".github/actions/build-suews/action.yml"
# Python code and expressions read a variable in another way than Bash.
READS_A_VARIABLE = (
    r"(?<!\\)\$\{?([A-Z][A-Z0-9_]*)\b|\benv\.([A-Z]\w*)"
    r"|environ(?:\.get\(|\[)[\"']([A-Z]\w*)"
)
SETS_A_VARIABLE = r"\b([A-Z][A-Z0-9_]*)\+?=|\b(?:for|read|mapfile -t) ([A-Z][A-Z0-9_]*)"
SET_BY_ITSELF = r"(?:GITHUB|RUNNER)_\w+|PIPESTATUS|BASH_SOURCE|HOME|PATH|PWD"


def every_job() -> Iterator[tuple[str, str, dict[str, Any], dict[str, Any]]]:
    """Give each job with the name of its workflow, its own name and its workflow.

    The action that builds a wheel counts as a job of a workflow that is called.
    """
    for path in sorted(WORKFLOWS.glob("*.yml")):
        for job_id, job in workflow(path.name)["jobs"].items():
            yield path.name, job_id, workflow(path.name), job
    action = yaml.safe_load(BUILD_ACTION.read_text(encoding="utf-8"))
    yield WHEELS, "build-suews", {"on": {"workflow_call": action}}, action["runs"]


def scripts_called_by(step: dict[str, Any]) -> list[str]:
    """Return the text of each script of this repository that a step names."""
    text = step.get("run") or str(step.get("with"))
    names = re.findall(r"[\w./-]+(?<!\.test)\.(?:js|py|sh)\b", text)
    paths = [REPO_ROOT / name for name in names]
    return [path.read_text(encoding="utf-8") for path in paths if path.is_file()]


def puts_out(step: dict[str, Any], output: str) -> bool:
    """Tell whether a step has this output, as far as this repository shows it."""
    if step.get("id") == "filter":
        return output.removesuffix("_files") in PATTERNS
    texts = [step["run"], *scripts_called_by(step)] if "run" in step else [output]
    return any(re.search(rf"\b{output}\b", text) for text in texts)


def on_one_line(part: dict[str, Any]) -> str:
    """Return a part of a workflow as text, with a space for each line break."""
    return json.dumps(part).replace(r"\n", " ")


def undefined_names(data: dict[str, Any], job: dict[str, Any]) -> set[str]:
    """Return what the expressions of a job read and its workflow does not have."""
    text = on_one_line(job)
    steps = {step.get("id"): step for step in job.get("steps", ())}
    (cell,) = lane_cells("native", ["cp312"], FULL)
    triggers = [data["on"].get(f"workflow_{by}") or {} for by in ("call", "dispatch")]
    needs = job.get("needs", ())
    names = {
        "inputs": {name for trigger in triggers for name in trigger.get("inputs", ())},
        "matrix": job.get("strategy", {}).get("matrix", ()),
        "matrix.cell": cell,
        "needs": [needs] if isinstance(needs, str) else needs,
        "steps": steps,
    }
    undefined = {
        f"{context}.{name}"
        for context, defined in names.items()
        for name in re.findall(rf"(?<![\w.-]){context}\.([\w-]+)", text)
        if name not in defined
    }
    for context, name, part, output in re.findall(
        r"(?<![\w.-])(needs|steps)\.([\w-]+)\.([\w-]+)(?:\.([\w-]+))?", text
    ):
        if context == "needs":
            has_part = part == "result"
            has_output = output in data["jobs"].get(name, {}).get("outputs", ())
        else:
            has_part = part in {"outcome", "conclusion"}
            has_output = puts_out(steps.get(name, {}), output)
        if not (has_part or (part == "outputs" and has_output)):
            undefined.add(f"{context}.{name}.{part}.{output}")
    return undefined


def undefined_variables(
    name: str, data: dict[str, Any], job: dict[str, Any]
) -> set[str]:
    """Return the variables that the steps of a job read and nobody sets.

    For the workflows of a build run, the scripts that a step calls count as well.
    """
    steps = job.get("steps", ())
    handed_on = [step["run"] for step in steps if "GITHUB_ENV" in step.get("run", "")]
    undefined = set()
    for step in steps:
        script = re.sub(r"(?m)^\s*#.*", "", step.get("run", ""))
        called = scripts_called_by(step) if name in WORKFLOWS_OF_A_RUN else []
        texts = [on_one_line({**step, "run": ""}), script, *called]
        given = {*data.get("env", ()), *job.get("env", ()), *step.get("env", ())}
        given |= variables(SETS_A_VARIABLE, *texts, *handed_on)
        undefined |= variables(READS_A_VARIABLE, *texts) - given
    return {name for name in undefined if not re.fullmatch(SET_BY_ITSELF, name)}


def variables(pattern: str, *texts: str) -> set[str]:
    """Return the names that any group of a pattern finds in a text."""
    found = (match for text in texts for match in re.finditer(pattern, text))
    return {match[match.lastindex] for match in found}


def test_every_name_that_a_workflow_reads_is_defined() -> None:
    """GitHub and Bash take one that is not for empty text, and say nothing."""
    undefined = {
        (job_id, read)
        for name, job_id, data, job in every_job()
        for read in undefined_names(data, job) | undefined_variables(name, data, job)
    }
    assert undefined == {
        ("deploy", "CONTRACTS_PYTHON"),  # for a run by hand
        ("sync", "CLAUDE_PLUGIN_ROOT"),  # text for the plugin, not for Bash
    }


# Read by programs from outside this repository, most of them by cibuildwheel.
READ_OUTSIDE = (
    r"CI|GH_(?:REPO|TOKEN)|MACOSX_DEPLOYMENT_TARGET|CIBW_(?:ARCHS|BEFORE_(?:ALL|BUILD|TEST)"
    r"|BUILD|BUILD_VERBOSITY|CONTAINER_ENGINE|ENVIRONMENT|ENVIRONMENT_PASS"
    r"|MANYLINUX_(?:AARCH64|X86_64)_IMAGE|REPAIR_WHEEL_COMMAND"
    r"|TEST_(?:COMMAND|REQUIRES|SKIP))(?:_(?:LINUX|MACOS|WINDOWS))?"
)


def test_every_name_that_a_workflow_sets_is_read() -> None:
    """A value under another name reaches nobody, and no program says so."""
    places = [".github/scripts", "benchmark", "docs/source/conf.py", "scripts", "src"]
    words = git(REPO_ROOT, "grep", "-ohwE", "[A-Z][A-Z0-9_]+", "--", *places)
    workflows = [*WORKFLOWS.glob("*.yml"), BUILD_ACTION]
    texts = [path.read_text(encoding="utf-8") for path in workflows]
    read = {*words.splitlines(), *variables(READS_A_VARIABLE, *texts)}
    unread = set()
    for _, job_id, data, job in every_job():
        steps, text = job.get("steps", ()), json.dumps([data["on"], job])
        for part in (data, job, *steps):
            unread |= {name for name in part.get("env", ()) if name not in read}
        for step in steps:
            written = r"([\w-]+)=[^\n]*>> *\"?\$\{?GITHUB_OUTPUT"
            for output in re.findall(written, step.get("run", "")):
                if f"steps.{step.get('id')}.outputs.{output}" not in text:
                    unread.add(f"{job_id}.{output}")
    assert {name for name in unread if not re.fullmatch(READ_OUTSIDE, name)} == {
        # Left over: what read them is gone.
        *("GATE_AXIS_SCHEMA", "IS_32_BIT", "build-suews.prefix", "wheel_lane.count")
    }


# Stands in for every program: notes the call, answers, and fails at one of them. It
# reads what a pipe brings, or the program before it would fail now and then.
STAND_INS = r"""
stand_in() {
  local call="${*//$'\n'/ }" line made=0
  echo "$call" >> "$CALLS"
  if [[ -p /dev/stdin ]]; then while read -r line; do :; done; fi
  echo -n "$ANSWER"
  while IFS= read -r line; do
    if [[ "$line" == "$call" ]]; then made=$((made + 1)); fi
  done < "$CALLS"
  [[ "$made $call" != "$FAILS" ]]
}
command_not_found_handle() { stand_in "$@"; }
source() { stand_in source "$@"; }
suews-validate() { stand_in suews-validate "$@"; }
docker() { while [[ "$1" != bash ]]; do shift; done; "$BASH" "${@:2}"; }
"""
A_CHECK = re.compile(r"test|check|audit|validate|lint|clippy")

runs_no_program = pytest.mark.skipif(
    sys.platform != "linux", reason="the Bash of macOS cannot stand in for a program"
)


def steps_that_check() -> Iterator[tuple[str, dict[str, Any]]]:
    """Give each step that calls a test or a check, with its job and all its variables.

    Each comes twice: with nothing in the place of a ``${{ }}`` and for an answer of
    a program, and with something.
    """
    given = {
        "matrix.cell.lane": "native",
        "matrix.cell.tier || inputs.test_tier": FULL,
        "inputs.lane_test_tier": FULL,
        "inputs.install_mcp": "true",
    }
    for _, job_id, data, job in every_job():
        for step in job.get("steps", ()):
            env = {**data.get("env", {}), **job.get("env", {}), **step.get("env", {})}
            env["ANSWER"] = "${{ }}"
            script = step.get("run") or env.get("CIBW_TEST_COMMAND", "")
            if A_CHECK.search(script) and step.get("shell") != "pwsh":
                text = json.dumps({**step, "run": script, "env": env})
                for value in (lambda _: "", lambda match: given.get(match[1], "x")):
                    filled_in = re.sub(r"\$\{\{ *(.*?) *\}\}", value, text)
                    yield job_id, json.loads(filled_in)


def run_without_programs(
    step: dict[str, Any], folder: Path, fails: str = ""
) -> tuple[int, list[str]]:
    """Run a step and return its exit code and the calls it makes.

    No program can start: ``PATH`` has none, one that is named with its folder loses
    it, and a function stands in for each. ``fails`` is the call that fails, behind
    its number among equal ones.
    """
    folder.mkdir(exist_ok=True)
    for name in re.findall(r"\btest/[\w/.]+", step["run"]):
        (folder / name).parent.mkdir(parents=True, exist_ok=True)
        (folder / name).touch() if "." in name else (folder / name).mkdir(exist_ok=True)
    functions, calls, written = (folder / name for name in ("in", "calls", "out"))
    functions.write_text(STAND_INS, encoding="utf-8")
    calls.write_text("", encoding="utf-8")
    written.write_text("", encoding="utf-8")
    places = {"HOME": folder, "RUNNER_TEMP": folder, "GITHUB_WORKSPACE": folder}
    places |= dict.fromkeys(("GITHUB_OUTPUT", "GITHUB_ENV", "GITHUB_PATH"), written)
    places |= {"GITHUB_STEP_SUMMARY": written, "PATH": folder / "empty"}
    places |= {"BASH_ENV": functions, "CALLS": calls, "FAILS": fails}
    pipefail = ["-o", "pipefail"] if step.get("shell") == "bash" else []
    script = re.sub(r"[^\s\"'=(]*/s?bin/", "", step["run"])
    done = subprocess.run(
        ["/bin/bash", "-e", *pipefail, "-c", script],
        cwd=folder,
        env={name: str(value) for name, value in {**step["env"], **places}.items()},
        # From a socket, Bash would read ~/.bashrc and not BASH_ENV.
        stdin=subprocess.DEVNULL,
        capture_output=True,
        check=False,
        timeout=60,
    )
    return done.returncode, calls.read_text(encoding="utf-8").splitlines()


# Asked for a text or for a yes: the step goes on without one.
QUESTIONS = (
    r"dirname|gfortran --version|id -[gu]|python -c import sys; print|wc -l"
    r'|git .*(?:cat-file -e|rev-parse --verify -q)|grep -(?:Fxq suews-docs|q "0-ci:)'
)


@runs_no_program
def test_a_program_that_fails_fails_its_step(tmp_path: Path) -> None:
    """``|| true`` after it, or a pipe without ``pipefail``, would hide it.

    Nothing is said here about a step that refuses what the stand-ins answer.
    """
    unnoticed = set()
    for number, (job_id, step) in enumerate(steps_that_check()):
        folder = tmp_path / str(number)
        _, calls = run_without_programs(step, folder)
        for made, call in enumerate(calls, start=1):
            fails = f"{calls[:made].count(call)} {call}"
            code, _ = run_without_programs(step, folder, fails)
            handed_on = "_exit=1\n" in (folder / "out").read_text(encoding="utf-8")
            if not (code or handed_on or re.match(QUESTIONS, call)):
                unnoticed.add((job_id, " ".join(call.split()[:3])))
    # Without it only a log is missing.
    assert unnoticed == {("snan-physics-pilot", "tee snan-report/snan-physics.log")}


def test_a_script_that_reports_an_error_stops() -> None:
    """The message alone turns nothing red."""
    says, stops = r" *(?:echo|printf) .*", r" *(?:exit [1-9]|status=1)"
    goes_on = rf"(?m)^{says}(?:::error|>&2).*\n(?:{says}\n)*+(?!{stops})"
    steps = [step for *_, job in every_job() for step in job.get("steps", ())]
    assert {
        step["name"] for step in steps if re.search(goes_on, step.get("run", ""))
    } == {
        "Check build result and capture errors",  # stops at its end
        # Its tests decide.
        "Install pure-Python dependencies and run wheel-free source lane",
    }


@runs_no_program
def test_the_test_jobs_collect_every_folder(tmp_path: Path) -> None:
    """One that is given fewer finds fewer tests, and they pass."""
    collected: dict[str, set[str]] = {}
    for number, (job_id, step) in enumerate(steps_that_check()):
        for call in run_without_programs(step, tmp_path / str(number))[1]:
            if "-m pytest " in call:
                folders = re.findall(r" ((?:benchmark/)?tests?(?:/\w+)*)(?= |$)", call)
                collected.setdefault(job_id, set()).update(folders)
    parts = {f"test/{part}" for part in ("tooling", "unit", "native", "e2e", "physics")}
    assert collected == {
        "source_lane": {"test"},
        "wheel_lane": {"test"},
        "python_coverage": {"test"},
        "lowest_direct_deps": parts,
        "snan-physics-pilot": {"test"},
        "paired_overhead": {"test"},
        "harness-and-history": {"benchmark/tests"},
    }
