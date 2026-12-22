"""Which runs the core-test guard accepts (``scripts/suews/check_core_guard.py``).

A green run of CI only ever shows the guard passing. These tests write the
metrics of a complete run, break one thing at a time, and check that the guard
names it.
"""

from __future__ import annotations

from collections.abc import Callable
import json
import os
from pathlib import Path
import re
import subprocess
import sys

import pytest
import yaml

from scripts.suews import ci_tiers
from scripts.suews.check_core_guard import DEFAULT_ALLOWLIST, EXACT_REFERENCE_TEST, main
from scripts.suews.pytest_shard import shard_of

pytestmark = [pytest.mark.tooling, pytest.mark.contract("C-TOOLING")]

REPO_ROOT = Path(__file__).resolve().parents[2]

# ---- The guard ----

TOOLING_CORE = "test/tooling/test_a.py::test_core"
UNIT_CORE = "test/unit/test_a.py::test_core"
UNIT_PLAIN = "test/unit/test_a.py::test_plain"
UNIT_SLOW = "test/unit/test_a.py::test_slow"
NATIVE_CASES = [f"test/native/test_a.py::test_case[{i}]" for i in range(10, 40)]
BRIDGE = "test/native/test_b.py::test_bridge"
QGIS_CORE = "test/native/test_b.py::test_core_in_qgis"
NEEDS_TOOL = "test/physics/test_a.py::test_needs_tool"
OPTIONAL_MODULE = "test/tooling/test_optional.py"

# Every test of a small suite, with its markers.
SUITE = {
    TOOLING_CORE: {"tooling", "core"},
    UNIT_CORE: {"unit", "core"},
    UNIT_PLAIN: {"unit", "os_compat"},
    UNIT_SLOW: {"unit", "slow"},
    **{test: {"native"} for test in NATIVE_CASES},
    BRIDGE: {"native", "smoke_bridge"},
    QGIS_CORE: {"native", "core", "qgis"},
    "test/physics/test_a.py::test_smoke": {"physics", "core", "smoke"},
    "test/physics/test_a.py::test_core": {"physics", "core"},
    "test/physics/test_a.py::test_plain": {"physics"},
    "test/physics/test_a.py::test_slow": {"physics", "slow"},
    NEEDS_TOOL: {"physics", "core"},
    EXACT_REFERENCE_TEST: {"physics", "core", "slow"},
}


def metrics_file(lane: str, python: str = "cp312", shard: str = "") -> str:
    """Return the name the workflows give the metrics of a Linux lane."""
    shard = shard and f"-shard-{shard}"
    records = "-pytest" if lane == "physics" else ""
    return f"{lane}-{python}-manylinux-x86_64{shard}{records}.json"


TOOLING = metrics_file("tooling")
UNIT = metrics_file("unit")
NATIVE = metrics_file("native")
PHYSICS = metrics_file("physics")
OS_COMPAT = metrics_file("os_compat")
ABI3_SMOKE = metrics_file("abi3_smoke", "cp315")

# The names the guard gives the lanes.
UNIT_LANE = "unit | cp312 | manylinux x86_64"
NATIVE_LANE = "native | cp312 | manylinux x86_64"
PHYSICS_LANE = "physics | cp312 | manylinux x86_64"


class Run:
    """The metrics of a complete run, for a test to break."""

    def __init__(self, tier: str = "physics-core", shards: int = 1) -> None:
        self.tier = tier
        self.markers = dict(SUITE)
        self.inventories = ["inventory-cp312-manylinux-x86_64.json"]
        self.skipped_modules = [OPTIONAL_MODULE]
        self.listed_modules = [OPTIONAL_MODULE]
        self.excused = {
            NEEDS_TOOL: ("physics", "skipped"),
            QGIS_CORE: ("native", "not run"),
        }
        # The outcome of each test, by metrics file. The physics lane leaves the
        # metrics of the build itself beside its test records.
        self.files: dict[str, dict[str, str]] = {
            "physics-cp312-manylinux-x86_64.json": {}
        }
        for lane in ci_tiers.LANE_TIERS:
            expression = ci_tiers.tier_expression(lane, tier)
            tests = {n for n, m in SUITE.items() if ci_tiers.matches(expression, m)}
            if lane == "physics" and tier == "physics-core":
                tests.add(EXACT_REFERENCE_TEST)
            python = "cp315" if lane == "abi3_smoke" else "cp312"
            total = shards if lane in {"unit", "native", "physics"} else 1
            for index in range(1, total + 1):
                shard = f"{index}-of-{total}" if total > 1 else ""
                self.files[metrics_file(lane, python, shard)] = {
                    test: "skipped" if test == NEEDS_TOOL else "passed"
                    for test in tests
                    if shard_of(test, total) == index
                }

    def write(self, root: Path) -> None:
        """Write what CI uploads to ``metrics``, and ``allowlist.json``."""
        inventory = {
            "nodes": [
                {"node_id": test, "markers": sorted(markers)}
                for test, markers in self.markers.items()
            ],
            "collection_skips": [
                {"node_id": module, "reason": "no module named 'x'"}
                for module in self.skipped_modules
            ],
        }
        metrics = {
            name: {
                "tests": [
                    {"node_id": test, "outcome": outcome}
                    for test, outcome in outcomes.items()
                ]
            }
            for name, outcomes in self.files.items()
        }
        for name, document in {
            **metrics,
            **dict.fromkeys(self.inventories, inventory),
        }.items():
            folder = root / "metrics" / Path(name).stem
            folder.mkdir(parents=True)
            (folder / name).write_text(json.dumps(document), encoding="utf-8")
        allowlist = {
            "allowed": [
                {"node_id": test, "lane": lane, "outcome": outcome, "reason": "known"}
                for test, (lane, outcome) in self.excused.items()
            ],
            "collection_skips": [{"node_id": module} for module in self.listed_modules],
        }
        (root / "allowlist.json").write_text(json.dumps(allowlist), encoding="utf-8")


@pytest.fixture
def judge(
    tmp_path: Path, capsys: pytest.CaptureFixture[str]
) -> Callable[..., list[str]]:
    """Return a function that runs the guard and returns what it finds wrong."""

    def _judge(run: Run, *flags: str, build_python: str = "cp312") -> list[str]:
        run.write(tmp_path)
        code = main([
            *(str(tmp_path / "metrics"), "--tier", run.tier),
            *("--physics-python", build_python, "--source-python", "cp312"),
            *("--abi3-smoke-python", json.dumps([build_python, "cp315"])),
            *("--allowlist", str(tmp_path / "allowlist.json")),
            *("--summary", str(tmp_path / "summary.md")),
            *flags,
        ])
        lines = capsys.readouterr().out.splitlines()
        verdict = lines.pop()
        while lines and not lines[0].startswith("[X] "):
            lines.pop(0)
        errors = [line.removeprefix("[X] ") for line in lines]
        assert code == bool(errors)
        assert verdict == f"Core-test guard {'failed' if errors else 'passed'}"
        summary = (tmp_path / "summary.md").read_text(encoding="utf-8")
        assert summary.startswith(f"## {verdict.replace('guard ', 'guard: ')}\n")
        assert "\n".join(errors) in summary
        return errors

    return _judge


@pytest.mark.parametrize("tier", ci_tiers.READY_TIERS)
@pytest.mark.parametrize("shards", [1, 3])
def test_a_complete_run_passes(
    judge: Callable[..., list[str]], tier: str, shards: int
) -> None:
    """At every tier that may merge, with whole lanes and with sharded ones."""
    assert not judge(Run(tier, shards), "--require-os-compat")


def test_a_passing_run_names_the_tests_it_excused(
    judge: Callable[..., list[str]], tmp_path: Path
) -> None:
    """The summary of a green run then shows what did not run."""
    assert not judge(Run("standard"))
    assert (
        f"{PHYSICS_LANE}: 1 tests excused by the allowlist\n"
        f"    {NEEDS_TOOL} (skipped: known)\n"
        f"{PHYSICS_LANE}: 3 of 4 required tests passed (5 tests ran)\n"
    ) in (tmp_path / "summary.md").read_text(encoding="utf-8")


def test_the_run_may_build_with_another_python(judge: Callable[..., list[str]]) -> None:
    """The lanes of the wheel then carry its name; those without a wheel do not."""
    run = Run()
    del run.files[OS_COMPAT]  # and a run need not have this lane
    for lane in (NATIVE, PHYSICS):
        run.files[lane.replace("cp312", "cp313")] = run.files.pop(lane)
    assert not judge(run, build_python="cp313")


NOT_UPLOADED = "no metrics file (lane missing or not uploaded)"
NOT_SELECTED = "-m 'unit and (core or not slow) and not qgis'"
NOT_NEEDED = "allowlist entries that do not apply; remove them"
MUST_PASS = f"{EXACT_REFERENCE_TEST} must be a physics core test and pass:"


@pytest.mark.parametrize(
    ("defect", "errors"),
    [
        pytest.param(
            lambda run: [run.files.pop(f) for f in (UNIT, OS_COMPAT, ABI3_SMOKE)],
            [
                f"{UNIT_LANE}: {NOT_UPLOADED}",
                f"abi3_smoke | cp315 | manylinux x86_64: {NOT_UPLOADED}",
                f"os_compat | cp312 | manylinux x86_64: {NOT_UPLOADED}",
            ],
            id="lanes-missing",
        ),
        *(
            pytest.param(
                lambda run, outcome=outcome: run.files[UNIT].update({
                    UNIT_CORE: outcome
                }),
                [
                    f"{UNIT_LANE}: 1 required tests did not pass",
                    f"    {UNIT_CORE}: {outcome or 'missing'}",
                ],
                id=f"core-test-{outcome or 'without-outcome'}",
            )
            for outcome in ("failed", "skipped", "xfailed", "")
        ),
        pytest.param(
            lambda run: run.files[UNIT].pop(UNIT_CORE),
            [
                f"{UNIT_LANE}: 1 of 2 tests selected by {NOT_SELECTED} did not run",
                f"    {UNIT_CORE}",
                f"{UNIT_LANE}: 1 required tests did not pass",
                f"    {UNIT_CORE}: not run",
            ],
            id="core-test-not-run",
        ),
        pytest.param(
            lambda run: run.files[UNIT].pop(UNIT_PLAIN),
            [
                f"{UNIT_LANE}: 1 of 2 tests selected by {NOT_SELECTED} did not run",
                f"    {UNIT_PLAIN}",
            ],
            id="plain-test-not-run",
        ),
        pytest.param(
            lambda run: run.files[UNIT].update({UNIT_SLOW: "passed"}),
            [
                f"{UNIT_LANE}: 1 tests ran that {NOT_SELECTED} does not select",
                f"    {UNIT_SLOW}",
            ],
            id="test-of-another-tier-run",
        ),
        pytest.param(
            lambda run: run.files[NATIVE].clear(),
            [
                f"{NATIVE_LANE}: 31 of 31 tests selected by"
                " -m 'native and (core or not slow) and not qgis' did not run",
                *(f"    {test}" for test in NATIVE_CASES[:25]),
                "    ... and 6 more",
            ],
            id="long-list-of-tests",
        ),
        pytest.param(
            lambda run: (run.files[TOOLING].clear(), run.markers.pop(TOOLING_CORE)),
            [
                "tooling | cp312 | manylinux x86_64: 0 of 0 tests selected by"
                " -m 'tooling and (core or not slow) and not qgis' did not run"
            ],
            id="no-test-left-to-select",
        ),
        pytest.param(
            lambda run: run.files[ABI3_SMOKE].update({BRIDGE: "skipped"}),
            [
                "abi3_smoke | cp315 | manylinux x86_64: 1 required tests did not pass",
                f"    {BRIDGE}: skipped",
            ],
            id="abi3-test-skipped",
        ),
        pytest.param(
            lambda run: (
                run.files[UNIT].update({UNIT_PLAIN: "skipped"}),
                run.excused.update({UNIT_PLAIN: ("unit", "skipped")}),
            ),
            [f"{UNIT_LANE}: {NOT_NEEDED}", f"    {UNIT_PLAIN}"],
            id="excused-test-is-not-core",
        ),
        pytest.param(
            lambda run: (
                run.files[UNIT].pop(UNIT_CORE),
                run.excused.update({UNIT_CORE: ("unit", "not run")}),
            ),
            [
                f"{UNIT_LANE}: 1 of 2 tests selected by {NOT_SELECTED} did not run",
                f"    {UNIT_CORE}",
                f"{UNIT_LANE}: {NOT_NEEDED}",
                f"    {UNIT_CORE}",
            ],
            id="excused-test-does-not-need-qgis",
        ),
        pytest.param(
            lambda run: run.excused.pop(QGIS_CORE),
            [
                f"{NATIVE_LANE}: 1 required tests did not pass",
                f"    {QGIS_CORE}: not run",
            ],
            id="qgis-test-not-listed",
        ),
        pytest.param(
            lambda run: run.listed_modules.clear(),
            [
                "test modules skipped at collection, so none of their tests are in the"
                " inventory; fix the dependency or allowlist the module",
                f"    {OPTIONAL_MODULE}: no module named 'x'",
            ],
            id="module-skipped",
        ),
        pytest.param(
            lambda run: run.skipped_modules.clear(),
            [
                "allowlisted modules no longer skip at collection; remove them",
                f"    {OPTIONAL_MODULE}",
            ],
            id="listed-module-no-longer-skips",
        ),
        pytest.param(
            lambda run: run.inventories.clear(),
            ["expected one test inventory, found 0"],
            id="no-inventory",
        ),
    ],
)
def test_each_defect_is_named(
    judge: Callable[..., list[str]], defect: Callable[[Run], object], errors: list[str]
) -> None:
    """With the lane and the tests it is about, and nothing else."""
    run = Run()
    defect(run)
    assert judge(run, "--require-os-compat") == errors


@pytest.mark.parametrize(
    ("defect", "errors"),
    [
        pytest.param(
            lambda run: run.files[PHYSICS].update({EXACT_REFERENCE_TEST: "skipped"}),
            [
                f"{PHYSICS_LANE}: 1 required tests did not pass",
                f"    {EXACT_REFERENCE_TEST}: skipped",
                f"{PHYSICS_LANE}: {MUST_PASS} skipped",
            ],
            id="reference-test-skipped",
        ),
        pytest.param(
            lambda run: (
                run.files[PHYSICS].update({EXACT_REFERENCE_TEST: "skipped"}),
                run.excused.update({EXACT_REFERENCE_TEST: ("physics", "skipped")}),
            ),
            [f"{PHYSICS_LANE}: {MUST_PASS} skipped"],
            id="reference-test-excused",
        ),
        pytest.param(
            lambda run: (
                run.files[PHYSICS].pop(EXACT_REFERENCE_TEST),
                run.markers.pop(EXACT_REFERENCE_TEST),
            ),
            [f"{PHYSICS_LANE}: {MUST_PASS} not run"],
            id="reference-test-renamed",
        ),
        pytest.param(
            lambda run: run.markers.update({EXACT_REFERENCE_TEST: {"physics"}}),
            [f"{PHYSICS_LANE}: {MUST_PASS} passed"],
            id="reference-test-no-longer-core",
        ),
        pytest.param(
            lambda run: run.files[PHYSICS].update({NEEDS_TOOL: "failed"}),
            [
                f"{PHYSICS_LANE}: 1 required tests did not pass",
                f"    {NEEDS_TOOL}: failed",
            ],
            id="excused-skip-fails",
        ),
        pytest.param(
            lambda run: run.files[PHYSICS].update({NEEDS_TOOL: "passed"}),
            [f"{PHYSICS_LANE}: {NOT_NEEDED}", f"    {NEEDS_TOOL}"],
            id="excused-skip-passes",
        ),
    ],
)
def test_each_defect_of_the_physics_lane_is_named(
    judge: Callable[..., list[str]], defect: Callable[[Run], object], errors: list[str]
) -> None:
    """Above all when the reference test did not pass."""
    run = Run("standard")
    defect(run)
    assert judge(run) == errors


def test_a_pull_request_runs_the_reference_test_too(
    judge: Callable[..., list[str]],
) -> None:
    """Its physics lane runs only the smoke tests beside it."""
    run = Run()
    del run.files[PHYSICS][EXACT_REFERENCE_TEST]
    assert judge(run) == [
        f"{PHYSICS_LANE}: 1 of 2 tests selected by"
        " -m 'physics and smoke and not (medium or slow)' did not run",
        f"    {EXACT_REFERENCE_TEST}",
        f"{PHYSICS_LANE}: 1 required tests did not pass",
        f"    {EXACT_REFERENCE_TEST}: not run",
        f"{PHYSICS_LANE}: {MUST_PASS} not run",
    ]


def test_a_missing_shard_is_named(judge: Callable[..., list[str]]) -> None:
    """Even one that had no test to run."""
    run = Run(shards=3)
    assert run.files.pop(metrics_file("unit", shard="2-of-3")) == {}
    assert judge(run) == [
        f"{UNIT_LANE}: expected shards 1..3 of 3, found 1-of-3, 3-of-3"
    ]


def test_a_test_in_the_wrong_shard_is_named(judge: Callable[..., list[str]]) -> None:
    """The shards then no longer split the suite as each of them believes."""
    run = Run(shards=3)
    first, second = (metrics_file("native", shard=f"{k}-of-3") for k in (1, 2))
    moved, outcome = run.files[first].popitem()
    run.files[second][moved] = outcome
    assert judge(run) == [
        f"{NATIVE_LANE}: tests ran in a shard they do not hash to",
        f"    {moved} (in 2-of-3)",
    ]


def test_two_records_of_one_lane_are_named(
    judge: Callable[..., list[str]], tmp_path: Path
) -> None:
    """Nothing says which of the two is the right one."""
    second = tmp_path / "metrics" / "again" / UNIT
    second.parent.mkdir(parents=True)
    second.write_text('{"tests": []}', encoding="utf-8")
    assert judge(Run()) == [f"more than one file is named {UNIT}"]


@pytest.mark.parametrize("tier", ["smoke", "core", "cfg", "all"])
def test_the_guard_judges_no_other_tier(
    judge: Callable[..., list[str]], tier: str
) -> None:
    """Neither a pull request nor the merge queue runs one of these."""
    with pytest.raises(SystemExit):
        judge(Run(tier))


def test_every_entry_of_the_allowlist_says_why() -> None:
    """The guard drops an entry that no longer applies; a reviewer reads the reason."""
    allowlist = json.loads(DEFAULT_ALLOWLIST.read_text(encoding="utf-8"))
    for entry in (*allowlist["allowed"], *allowlist["collection_skips"]):
        assert entry["reason"].strip(), entry


# ---- What each lane runs ----

EVERY_TIER = set(ci_tiers.PHYSICS_TIERS)


@pytest.mark.parametrize(
    ("lane", "markers", "tiers"),
    [
        ("unit", "unit smoke", EVERY_TIER),
        ("unit", "unit core", EVERY_TIER - {"smoke", "cfg"}),
        ("unit", "unit cfg", EVERY_TIER - {"smoke", "core"}),
        ("unit", "unit", {*ci_tiers.READY_TIERS, "all"}),
        ("unit", "unit core slow", {*ci_tiers.READY_TIERS, "all"}),
        ("unit", "unit slow", {"all"}),
        ("unit", "unit core qgis", {"all"}),
        ("unit", "native core", set()),
        ("physics", "physics smoke", EVERY_TIER),
        ("physics", "physics core", {"core", "standard", "physics-full", "all"}),
        ("physics", "physics", {"standard", "physics-full", "all"}),
        ("physics", "physics core slow", {"standard", "physics-full", "all"}),
        ("physics", "physics slow", {"physics-full", "all"}),
        ("os_compat", "unit os_compat", {*ci_tiers.READY_TIERS, "all"}),
        ("abi3_smoke", "native smoke_bridge", EVERY_TIER),
        ("abi3_smoke", "native smoke_bridge slow", set()),
        ("abi3_smoke", "native core", set()),
    ],
)
def test_the_tiers_that_run_a_test(lane: str, markers: str, tiers: set[str]) -> None:
    """By the lane it belongs to and by its markers."""
    assert tiers == {
        tier
        for tier in EVERY_TIER
        if ci_tiers.matches(ci_tiers.tier_expression(lane, tier), markers.split())
    }


def test_a_lane_asks_for_its_expression() -> None:
    """On the command line, where a wrong name is refused."""
    asked = subprocess.run(
        [sys.executable, "scripts/suews/ci_tiers.py", "native", "standard"],
        cwd=REPO_ROOT,
        capture_output=True,
        text=True,
        check=True,
    )
    assert asked.stdout == f"{ci_tiers.tier_expression('native', 'standard')}\n"
    for wrong in (["api", "standard"], ["native", "nightly"], ["native"]):
        assert ci_tiers.main(wrong) == 2, wrong


def test_the_wheel_build_runs_the_physics_tiers_of_the_table() -> None:
    """cibuildwheel takes one command line, so the action spells them out."""
    action = yaml.safe_load(
        (REPO_ROOT / ".github/actions/build-suews/action.yml").read_text(
            encoding="utf-8"
        )
    )
    (command,) = (
        step["env"]["CIBW_TEST_COMMAND"]
        for step in action["runs"]["steps"]
        if "CIBW_TEST_COMMAND" in step.get("env", {})
    )
    tiers = re.findall(
        r"inputs\.test_tier == '([a-z-]+)' && '-m (?:\"([^\"]+)\"|([a-z]+))", command
    )
    assert {t: quoted or bare for t, quoted, bare in tiers} == ci_tiers.PHYSICS_TIERS
    assert f"--suews-include-node {EXACT_REFERENCE_TEST}" in command
    # A line break outside ${{ }} would end the command and drop the flags after it.
    assert "\n" not in re.sub(r"\$\{\{.*?\}\}", "", command, flags=re.DOTALL)

    overhead = REPO_ROOT / ".github/workflows/ci-metrics-overhead.yml"
    standard = ci_tiers.PHYSICS_TIERS["standard"]
    assert f'-m "{standard}"' in overhead.read_text(encoding="utf-8")


def test_a_test_of_the_installed_commands_runs_in_the_native_lane() -> None:
    """The unit lane installs no wheel, so it would skip there and never run."""
    checked = 0
    for path in (*REPO_ROOT.glob("test/unit/*.py"), *REPO_ROOT.glob("test/e2e/*.py")):
        source = path.read_text(encoding="utf-8")
        if re.search(r"shutil\.which\(\s*\"suews", source):
            checked += 1
            assert "pytest.mark.native" in source, path
            assert "pytest.mark.unit" not in source, path
    assert checked


# ---- Keeping one test that the marker expression leaves out ----


@pytest.fixture
def run_with_included_test(
    tmp_path: Path,
) -> Callable[..., subprocess.CompletedProcess[str]]:
    """Return a function that runs a small suite under the repository's conftest."""
    marks = ["physics", "smoke", "slow", "contract", "core", "medium"]
    files = {
        "pytest.ini": "[pytest]\nmarkers =\n" + "".join(f"    {m}: x\n" for m in marks),
        "conftest.py": (REPO_ROOT / "test/conftest.py").read_text(encoding="utf-8"),
        "test_sample.py": (
            "import pytest\n"
            "pytestmark = [pytest.mark.physics, pytest.mark.contract('C-RESPONSE')]\n"
            "@pytest.mark.smoke\ndef test_a(): pass\n"
            "@pytest.mark.slow\ndef test_reference(): pass\n"
            "@pytest.mark.smoke\ndef test_b(): pass\n"
            "@pytest.mark.slow\ndef test_other(): pass\n"
        ),
        "reverse.py": (
            "import pytest\n"
            "@pytest.hookimpl(trylast=True)\n"
            "def pytest_collection_modifyitems(items): items.reverse()\n"
        ),
    }
    for name, content in files.items():
        (tmp_path / name).write_text(content, encoding="utf-8")
    env = {**os.environ, "PYTHONPATH": f"{tmp_path}{os.pathsep}{REPO_ROOT}"}
    env.pop("SUEWS_SOURCE_LANE_ONLY", None)

    def _run(
        *args: str, included: str = "test_reference", **more: str
    ) -> subprocess.CompletedProcess[str]:
        command = [sys.executable, "-m", "pytest", "-q", "-c", "pytest.ini"]
        command += [
            "-m",
            "smoke",
            "--suews-include-node",
            f"test_sample.py::{included}",
        ]
        return subprocess.run(
            [*command, *args, "test_sample.py"],
            cwd=tmp_path,
            env={**env, **more},
            capture_output=True,
            text=True,
            check=False,
        )

    return _run


def test_the_included_test_runs_with_the_selected_ones(
    run_with_included_test: Callable[..., subprocess.CompletedProcess[str]],
    tmp_path: Path,
) -> None:
    """In every worker, and its record joins theirs in one metrics file."""
    metrics = tmp_path / "metrics.json"
    proc = run_with_included_test(
        *("-p", "scripts.suews.pytest_ci_metrics", "-n", "2"),
        SUEWS_CI_METRICS=str(metrics),
    )
    assert proc.returncode == 0, proc.stdout + proc.stderr
    tests = json.loads(metrics.read_text(encoding="utf-8"))["tests"]
    assert {test["node_id"] for test in tests} == {
        "test_sample.py::test_a",
        "test_sample.py::test_reference",
        "test_sample.py::test_b",
    }


def test_the_included_test_leaves_the_order_of_the_others_alone(
    run_with_included_test: Callable[..., subprocess.CompletedProcess[str]],
) -> None:
    """Another plugin may have sorted them.

    An included test goes before the test it preceded, or to the end.
    """
    proc = run_with_included_test(
        *("-p", "reverse", "--collect-only"),
        *("--suews-include-node", "test_sample.py::test_other"),
    )
    assert proc.stdout.split()[:4] == [
        "test_sample.py::test_reference",
        "test_sample.py::test_b",
        "test_sample.py::test_a",
        "test_sample.py::test_other",
    ], proc.stdout + proc.stderr


@pytest.mark.parametrize(
    ("args", "included", "message"),
    [
        ([], "test_renamed", "did not match any collected test"),
        (["-k", "a"], "test_reference", "cannot be combined with -k"),
        (
            ["-p", "scripts.suews.pytest_shard", "--suews-shard", "1/2"],
            "test_reference",
            "cannot be combined with --suews-shard",
        ),
    ],
    ids=["renamed", "keyword", "shard"],
)
def test_a_run_that_could_lose_the_included_test_stops(
    run_with_included_test: Callable[..., subprocess.CompletedProcess[str]],
    args: list[str],
    included: str,
    message: str,
) -> None:
    """Before it runs anything."""
    proc = run_with_included_test(*args, included=included)
    assert proc.returncode == pytest.ExitCode.USAGE_ERROR, proc.stdout + proc.stderr
    assert message in proc.stdout + proc.stderr
