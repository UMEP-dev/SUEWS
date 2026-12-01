"""Contract tests for the exercise-docs merge gate (gh#2187).

Each acceptance bullet of gh#2187 is exercised against recorded pull-request
states (``test/fixtures/exercise_docs_gate/snapshots.json``, in the shape the
checker fetches from GitHub) and a throwaway git repository whose base commit
holds baseline entries copied from ``test/fixtures/exercise_docs_gate/baseline``.
"""

from __future__ import annotations

import copy
import hashlib
import importlib.util
import json
import os
from pathlib import Path
import re
import shutil
import subprocess
import sys

import pytest
import yaml

pytestmark = [pytest.mark.tooling, pytest.mark.contract("C-TOOLING")]

REPO_ROOT = Path(__file__).resolve().parents[2]
SCRIPT = REPO_ROOT / ".github/scripts/check_exercise_docs.py"
WORKFLOW = REPO_ROOT / ".github/workflows/exercise-docs-gate.yml"
FIXTURES = REPO_ROOT / "test/fixtures/exercise_docs_gate"
GUIDE = "docs/source/guide.rst"
OTHER = "docs/source/other.rst"
GENERATED = "docs/source/gen.rst"
GUIDE_TEXT = ":doc-source: hand-written\n\nGuide\n=====\n\nRun ``suews run``.\n"
OTHER_TEXT = ":doc-source: hand-written\n\nOther\n=====\n\nDownload the data.\n"
GENERATED_TEXT = (
    ":doc-source: generated\n:doc-generator: gen.py\n\nGenerated\n=========\n"
)
MODEL_KEY = ("v13.5", "model-a")

pytest.importorskip("yaml", reason="workflow contract reads the YAML workflow")


def _load_checker():
    spec = importlib.util.spec_from_file_location("check_exercise_docs", SCRIPT)
    assert spec is not None and spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    sys.modules[spec.name] = module
    spec.loader.exec_module(module)
    return module


gate = _load_checker()


# ---------------------------------------------------------------------------
# Throwaway repository
# ---------------------------------------------------------------------------


class Repo:
    """A minimal git repository with a base commit and a PR branch."""

    def __init__(self, root: Path) -> None:
        self.root = root

    def git(self, *args: str) -> str:
        return subprocess.run(
            ["git", "-C", str(self.root), *args],
            capture_output=True,
            text=True,
            check=True,
        ).stdout.strip()

    def show(self, commit: str, path: str) -> bytes:
        """Return the exact bytes of ``path`` at ``commit``."""
        return subprocess.run(
            ["git", "-C", str(self.root), "show", f"{commit}:{path}"],
            capture_output=True,
            check=True,
        ).stdout

    def write(self, path: str, text: str) -> None:
        target = self.root / path
        target.parent.mkdir(parents=True, exist_ok=True)
        target.write_text(text, encoding="utf-8")

    def commit(self, message: str) -> str:
        self.git("add", "-A")
        self.git("commit", "-q", "-m", message)
        return self.git("rev-parse", "HEAD")


@pytest.fixture
def git_env(monkeypatch: pytest.MonkeyPatch, tmp_path: Path) -> None:
    """Isolate git from the developer's configuration and any outer repository."""
    for name in ("GIT_DIR", "GIT_WORK_TREE", "GIT_INDEX_FILE", "GIT_OBJECT_DIRECTORY"):
        monkeypatch.delenv(name, raising=False)
    monkeypatch.setenv("GIT_CONFIG_GLOBAL", str(tmp_path / "gitconfig"))
    monkeypatch.setenv("GIT_CONFIG_NOSYSTEM", "1")
    monkeypatch.setenv("GIT_AUTHOR_NAME", "Test")
    monkeypatch.setenv("GIT_AUTHOR_EMAIL", "test@example.invalid")
    monkeypatch.setenv("GIT_COMMITTER_NAME", "Test")
    monkeypatch.setenv("GIT_COMMITTER_EMAIL", "test@example.invalid")
    monkeypatch.delenv("GITHUB_STEP_SUMMARY", raising=False)


def _make_repo(tmp_path: Path, *, baselines: bool = True) -> Repo:
    repo = Repo(tmp_path / "repo")
    repo.root.mkdir(parents=True)
    repo.git("init", "-q", "-b", "master")
    repo.write(
        "MAINTAINERS.md", (FIXTURES / "MAINTAINERS.md").read_text(encoding="utf-8")
    )
    repo.write(GUIDE, GUIDE_TEXT)
    repo.write(OTHER, OTHER_TEXT)
    repo.write(GENERATED, GENERATED_TEXT)
    repo.write("docs/source/gen.py", "")
    if baselines:
        for page in (GUIDE, OTHER):
            src = FIXTURES / "baseline" / f"{page}.json"
            repo.write(gate.baseline_path(page), src.read_text(encoding="utf-8"))
    repo.base = repo.commit("base")
    repo.git("checkout", "-q", "-b", "pr")
    return repo


def _page_entry(repo: Repo, path: str, commit: str, findings: list[dict]) -> dict:
    digest = hashlib.sha256(repo.show(commit, path)).hexdigest()
    sources = [{"path": path, "sha256": digest}]
    page_hash = gate.page_hash([(path, digest)])
    key = [page_hash, *MODEL_KEY]
    baseline_file = gate.baseline_path(path)
    has_baseline = bool(repo.git("ls-tree", repo.base, "--", baseline_file))
    return {
        "path": path,
        "selection_reason": "changed directly",
        "commit": commit,
        "page_hash": page_hash,
        "sources": sources,
        "cache_key": key,
        "independent_cache_keys": [key, [page_hash, "v13.5", "model-b"]],
        "status": "exercised",
        "complete": True,
        "baseline": {"path": baseline_file, "revision": repo.base}
        if has_baseline
        else None,
        "findings": findings,
        "untested_scope": [],
        "blockers": [],
        "evidence": ["run-record pr/comparison"],
    }


KNOWN = {
    "id": "guide-F1",
    "summary": "Step 2 still promises an output file the command does not write.",
    "classification": "known",
    "verification": "observed",
    "evidence": ["run-record pr/route-a#step-2"],
    "baseline_id": "guide-F1",
}


def _report(repo: Repo, head: str, pages: list[dict], **extra) -> dict:
    new = sum(f["classification"] == "new" for p in pages for f in p["findings"])
    report = {
        "schema_version": 1,
        "mode": "pr",
        "base_commit": repo.base,
        "head_commit": head,
        "merge_base_commit": repo.base,
        "pages": pages,
        "removed_pages": [],
        "new_findings": new,
        "verdict": "new-findings" if new else "no-new-findings",
    }
    report.update(extra)
    return report


def _body(report: dict | str) -> str:
    payload = report if isinstance(report, str) else json.dumps(report, indent=2)
    return (
        "exercise-docs report for this PR.\n\n"
        f"{gate.MARKER_OPEN}\n```json\n{payload}\n```\n{gate.MARKER_CLOSE}\n"
    )


def _snapshot(name: str, report: dict | str | None = None) -> dict:
    states = json.loads((FIXTURES / "snapshots.json").read_text(encoding="utf-8"))
    state = copy.deepcopy(states[name])
    for comment in state["comments"]:
        if comment["body"] == "REPORT_BODY":
            assert report is not None
            comment["body"] = _body(report)
    return state


@pytest.fixture
def pr(git_env, tmp_path: Path) -> tuple[Repo, str]:
    """A PR that edits the hand-written guide page once."""
    repo = _make_repo(tmp_path)
    repo.write(GUIDE, GUIDE_TEXT + "\nRun ``suews validate`` first.\n")
    head = repo.commit("edit guide")
    return repo, head


def _evaluate(repo: Repo, head: str, snapshot: dict):
    return gate.evaluate(gate.Git(repo.root), repo.base, head, snapshot)


def _signed_report(repo: Repo, head: str, findings=None) -> dict:
    """Report on the guide page; by default it carries its one baseline finding."""
    findings = [KNOWN] if findings is None else findings
    return _report(repo, head, [_page_entry(repo, GUIDE, head, findings)])


# ---------------------------------------------------------------------------
# Acceptance: unaffected pull requests
# ---------------------------------------------------------------------------


def test_pr_without_hand_written_change_passes(git_env, tmp_path: Path) -> None:
    """A PR changing only generated pages and code needs no report or label."""
    repo = _make_repo(tmp_path)
    repo.write(GENERATED, GENERATED_TEXT + "\nMore.\n")
    repo.write("src/module.py", "x = 1\n")
    head = repo.commit("code and generated page")

    result = _evaluate(repo, head, _snapshot("no_report"))

    assert result.passed
    assert result.changed == []


# ---------------------------------------------------------------------------
# Acceptance: each failing condition
# ---------------------------------------------------------------------------


def test_fails_without_report(pr) -> None:
    repo, head = pr
    result = _evaluate(repo, head, _snapshot("no_report"))
    assert result.changed == [GUIDE]
    assert any("no exercise-docs PR report" in f for f in result.failures)


def test_fails_with_stale_report(pr) -> None:
    """A page edit after the reported commit needs a fresh report."""
    repo, head = pr
    report = _signed_report(repo, head)
    repo.write(GUIDE, GUIDE_TEXT + "\nEdited again after the run.\n")
    new_head = repo.commit("edit after report")

    result = _evaluate(repo, new_head, _snapshot("signed_off", report))

    assert any("changed after the report was run" in f for f in result.failures)


def test_fails_when_report_misses_a_changed_page(git_env, tmp_path: Path) -> None:
    repo = _make_repo(tmp_path)
    repo.write(GUIDE, GUIDE_TEXT + "\nNew.\n")
    repo.write(OTHER, OTHER_TEXT + "\nNew.\n")
    head = repo.commit("edit two pages")
    report = _signed_report(repo, head)

    result = _evaluate(repo, head, _snapshot("signed_off", report))

    assert result.changed == [GUIDE, OTHER]
    assert result.failures == [
        f"{OTHER}: changed hand-written page missing from the report"
    ]


def test_fails_without_label(pr) -> None:
    repo, head = pr
    result = _evaluate(repo, head, _snapshot("no_label", _signed_report(repo, head)))
    assert result.failures == ["label '0-docs:exercised' is not on the pull request"]


@pytest.mark.parametrize(
    ("state", "message"),
    [
        ("label_by_author", "applied by the pull request's author"),
        ("label_by_module_owner", "@module-owner, who is not a maintainer"),
        ("label_by_bot", "@github-actions[bot], who is not a maintainer"),
        ("relabelled_by_author", "@contributor, who is not a maintainer"),
        ("label_before_report_edit", "applied before the report comment"),
    ],
)
def test_fails_when_label_is_not_an_independent_maintainer_sign_off(
    pr, state: str, message: str
) -> None:
    """Author, module owner, bot, re-applied and stale labels are all refused."""
    repo, head = pr
    result = _evaluate(repo, head, _snapshot(state, _signed_report(repo, head)))
    assert len(result.failures) == 1
    assert message in result.failures[0]


def test_passes_when_all_three_conditions_hold(pr) -> None:
    repo, head = pr
    result = _evaluate(repo, head, _snapshot("signed_off", _signed_report(repo, head)))
    assert result.passed, result.failures
    assert result.verdict == "no-new-findings"


def test_report_at_earlier_commit_stays_current_when_page_unchanged(pr) -> None:
    """A later push that leaves the page alone keeps the report current."""
    repo, head = pr
    report = _signed_report(repo, head)
    repo.write("src/module.py", "x = 2\n")
    new_head = repo.commit("unrelated change")

    result = _evaluate(repo, new_head, _snapshot("signed_off", report))

    assert result.passed, result.failures


# ---------------------------------------------------------------------------
# Acceptance: baseline comparison
# ---------------------------------------------------------------------------


def test_known_baseline_finding_does_not_fail_once_labelled(pr) -> None:
    repo, head = pr
    report = _signed_report(repo, head, findings=[KNOWN])
    result = _evaluate(repo, head, _snapshot("signed_off", report))
    assert result.passed, result.failures
    assert result.verdict == "no-new-findings"


def test_new_finding_is_reported_and_left_to_the_label(pr) -> None:
    """New findings do not fail the check; the maintainer's label covers them."""
    repo, head = pr
    report = _signed_report(repo, head, findings=[KNOWN, NEW_FINDING])
    result = _evaluate(repo, head, _snapshot("signed_off", report))
    assert result.passed, result.failures
    assert result.verdict == "new-findings"


def test_known_finding_must_exist_in_the_baseline(pr) -> None:
    repo, head = pr
    bogus = {**KNOWN, "baseline_id": "guide-F99"}
    report = _signed_report(repo, head, findings=[bogus])
    result = _evaluate(repo, head, _snapshot("signed_off", report))
    assert any("guide-F99" in f for f in result.failures)


def test_report_must_compare_against_existing_baseline(pr) -> None:
    repo, head = pr
    report = _signed_report(repo, head)
    report["pages"][0]["baseline"] = None
    result = _evaluate(repo, head, _snapshot("signed_off", report))
    assert any("does not compare against the baseline" in f for f in result.failures)


def test_every_baseline_finding_must_be_accounted_for(pr) -> None:
    """A recorded finding cannot silently drop out of the report."""
    repo, head = pr
    report = _signed_report(repo, head, findings=[])
    result = _evaluate(repo, head, _snapshot("signed_off", report))
    assert result_has(result, "['guide-F1'] are not accounted for")


def test_untested_known_finding_must_be_listed_as_untested_scope(pr) -> None:
    """An untested known finding is a gap, so the page cannot be complete."""
    repo, head = pr
    untested = {**KNOWN, "verification": "untested"}
    unlisted = _signed_report(repo, head, findings=[untested])
    listed = _signed_report(repo, head, findings=[untested])
    listed["pages"][0].update(
        complete=False, untested_scope=["step 2 not rerun (guide-F1)"]
    )
    listed["verdict"] = "incomplete"

    refused = _evaluate(repo, head, _snapshot("signed_off", unlisted))
    accepted = _evaluate(repo, head, _snapshot("signed_off", listed))

    assert result_has(refused, "untested findings ['guide-F1'] must be listed")
    assert accepted.passed, accepted.failures
    assert accepted.verdict == "incomplete"


def test_baseline_changed_since_report_needs_fresh_report(git_env, tmp_path) -> None:
    """A report read against an older baseline entry is stale once it changes."""
    repo = _make_repo(tmp_path)
    old_base = repo.base
    repo.git("checkout", "-q", "master")
    entry = json.loads(
        (FIXTURES / "baseline" / f"{GUIDE}.json").read_text(encoding="utf-8")
    )
    entry["findings"][0]["summary"] = "Reworded after triage."
    repo.write(gate.baseline_path(GUIDE), json.dumps(entry))
    new_base = repo.commit("update baseline on master")
    repo.git("checkout", "-q", "pr")
    repo.write(GUIDE, GUIDE_TEXT + "\nEdited.\n")
    head = repo.commit("edit guide")
    report = _signed_report(repo, head)
    assert report["base_commit"] == old_base
    result = gate.evaluate(
        gate.Git(repo.root), new_base, head, _snapshot("signed_off", report)
    )
    assert result_has(result, "changed since the report read it")


def test_baseline_must_be_read_on_the_base_branch(pr) -> None:
    """A baseline revision on the PR branch could carry forged known findings."""
    repo, head = pr
    forged = json.loads(
        (FIXTURES / "baseline" / f"{GUIDE}.json").read_text(encoding="utf-8")
    )
    forged["findings"].append({**forged["findings"][0], "id": "guide-F9"})
    repo.write(gate.baseline_path(GUIDE), json.dumps(forged))
    forged_rev = repo.commit("forge baseline")
    repo.write(
        gate.baseline_path(GUIDE),
        (FIXTURES / "baseline" / f"{GUIDE}.json").read_text(encoding="utf-8"),
    )
    head = repo.commit("restore baseline")
    report = _signed_report(repo, head, findings=[{**KNOWN, "baseline_id": "guide-F9"}])
    report["pages"][0]["baseline"]["revision"] = forged_rev
    result = _evaluate(repo, head, _snapshot("signed_off", report))
    assert result_has(result, "must be the report's base_commit")


# ---------------------------------------------------------------------------
# Selection and report handling
# ---------------------------------------------------------------------------


INCLUDE = "docs/source/banner.txt"


def _repo_with_include(tmp_path: Path) -> Repo:
    repo = _make_repo(tmp_path)
    repo.git("checkout", "-q", "master")
    repo.write(INCLUDE, "Note: legacy page.\n")
    repo.write(GUIDE, GUIDE_TEXT + "\n.. include:: /banner.txt\n")
    repo.base = repo.commit("guide includes a banner")
    repo.git("checkout", "-q", "-B", "pr")
    return repo


def test_include_only_change_selects_the_including_page(git_env, tmp_path) -> None:
    repo = _repo_with_include(tmp_path)
    repo.write(INCLUDE, "Note: this page is legacy.\n")
    head = repo.commit("edit banner")
    result = _evaluate(repo, head, _snapshot("no_report"))
    assert result.changed == [GUIDE]
    assert not result.passed


def test_report_must_list_included_sources(git_env, tmp_path) -> None:
    repo = _repo_with_include(tmp_path)
    repo.write(INCLUDE, "Note: this page is legacy.\n")
    head = repo.commit("edit banner")
    omitted = _signed_report(repo, head)
    page = _page_entry(repo, GUIDE, head, [KNOWN])
    digest = hashlib.sha256(repo.show(head, INCLUDE)).hexdigest()
    page["sources"] = sorted(
        [*page["sources"], {"path": INCLUDE, "sha256": digest}],
        key=lambda src: src["path"],
    )
    page["page_hash"] = gate.page_hash([
        (s["path"], s["sha256"]) for s in page["sources"]
    ])
    keys = [[page["page_hash"], *MODEL_KEY], [page["page_hash"], "v13.5", "model-b"]]
    page["cache_key"], page["independent_cache_keys"] = keys[0], keys
    listed = _report(repo, head, [page])

    missing = _evaluate(repo, head, _snapshot("signed_off", omitted))
    complete = _evaluate(repo, head, _snapshot("signed_off", listed))

    assert result_has(
        missing, "report sources omit included files ['docs/source/banner.txt']"
    )
    assert complete.passed, complete.failures


def test_relabelling_a_page_away_from_hand_written_does_not_dodge_the_gate(
    git_env, tmp_path: Path
) -> None:
    repo = _make_repo(tmp_path)
    repo.write(
        GUIDE, GUIDE_TEXT.replace("hand-written", "generated\n:doc-generator: gen.py")
    )
    head = repo.commit("relabel")
    result = _evaluate(repo, head, _snapshot("no_report"))
    assert result.changed == [GUIDE]
    assert not result.passed


def test_deleted_page_must_be_listed_as_removed(git_env, tmp_path: Path) -> None:
    repo = _make_repo(tmp_path)
    (repo.root / OTHER).unlink()
    head = repo.commit("delete page")
    report = _report(repo, head, [])

    missing = _evaluate(repo, head, _snapshot("signed_off", report))
    report["removed_pages"] = [{"path": OTHER, "reason": "page retired"}]
    listed = _evaluate(repo, head, _snapshot("signed_off", report))

    assert result_has(missing, "missing from the report's removed_pages")
    assert listed.passed, listed.failures


def result_has(result, text: str) -> bool:
    """Return True when any failure contains ``text``."""
    return any(text in f for f in result.failures)


def test_deleting_a_signed_off_page_needs_a_fresh_report(pr) -> None:
    """An approved report on a surviving page does not sign off its deletion."""
    repo, head = pr
    report = _signed_report(repo, head)
    (repo.root / GUIDE).unlink()
    new_head = repo.commit("delete the approved page")
    stale = copy.deepcopy(report)
    stale["removed_pages"] = [{"path": GUIDE, "reason": "page retired"}]

    kept_in_pages = _evaluate(repo, new_head, _snapshot("signed_off", report))
    pinned_before = _evaluate(repo, new_head, _snapshot("signed_off", stale))

    assert result_has(kept_in_pages, "missing from the report's removed_pages")
    assert result_has(pinned_before, "still present at the report's head_commit")


def test_untested_known_finding_keeps_its_evidence(pr) -> None:
    repo, head = pr
    untested = {**KNOWN, "verification": "untested", "evidence": []}
    report = _signed_report(repo, head, findings=[untested])
    report["pages"][0].update(complete=False, untested_scope=["step 2 not rerun"])
    report["verdict"] = "incomplete"
    result = _evaluate(repo, head, _snapshot("signed_off", report))
    assert result_has(result, "a finding must point to its evidence")


def test_deletion_needs_a_readable_report_head_commit(git_env, tmp_path) -> None:
    """A report whose head_commit cannot be read cannot sign off a deletion."""
    repo = _make_repo(tmp_path)
    (repo.root / OTHER).unlink()
    head = repo.commit("delete page")
    report = _report(repo, head, [], head_commit="f" * 40)
    report["removed_pages"] = [{"path": OTHER, "reason": "page retired"}]

    result = _evaluate(repo, head, _snapshot("signed_off", report))

    assert result_has(result, "the deletion cannot be confirmed")


MOVED = "docs/source/guide-moved.rst"


def test_renamed_page_is_compared_with_its_source_baseline(git_env, tmp_path) -> None:
    """A rename keeps the source page's recorded findings in the comparison."""
    repo = _make_repo(tmp_path)
    repo.git("mv", GUIDE, MOVED)
    head = repo.commit("rename guide")
    source_ref = {"path": gate.baseline_path(GUIDE), "revision": repo.base}

    def report_with(baseline, findings):
        page = _page_entry(repo, MOVED, head, findings)
        page["baseline"] = baseline
        return _report(repo, head, [page])

    no_baseline = report_with(None, [])
    dropped = report_with(source_ref, [])
    carried = report_with(source_ref, [KNOWN])

    results = [
        _evaluate(repo, head, _snapshot("signed_off", r))
        for r in (no_baseline, dropped, carried)
    ]

    assert results[0].renamed == {MOVED: GUIDE}
    assert result_has(results[0], "does not compare against the baseline entry")
    assert result_has(results[1], "['guide-F1'] are not accounted for")
    assert results[2].passed, results[2].failures


def _repo_including(tmp_path: Path, guide_suffix: str, files: dict[str, str]) -> Repo:
    repo = _make_repo(tmp_path)
    repo.git("checkout", "-q", "master")
    for path, text in files.items():
        repo.write(path, text)
    repo.write(GUIDE, GUIDE_TEXT + guide_suffix)
    repo.base = repo.commit("guide with includes")
    repo.git("checkout", "-q", "-B", "pr")
    return repo


def test_include_is_followed_through_any_extension(git_env, tmp_path) -> None:
    """guide.rst -> fragment.rstinc -> commands.txt: the last file is a dependency."""
    repo = _repo_including(
        tmp_path,
        "\n.. include:: fragment.rstinc\n",
        {
            "docs/source/fragment.rstinc": "Intro.\n\n.. include:: commands.txt\n",
            "docs/source/commands.txt": "suews run\n",
        },
    )
    repo.write("docs/source/commands.txt", "suews run --verbose\n")
    head = repo.commit("edit nested include")
    assert _evaluate(repo, head, _snapshot("no_report")).changed == [GUIDE]


def test_literalinclude_content_is_not_parsed(git_env, tmp_path) -> None:
    """Text inside a literally included file names no further dependency."""
    repo = _repo_including(
        tmp_path,
        "\n.. literalinclude:: shown.rst\n",
        {
            "docs/source/shown.rst": ".. include:: hidden.txt\n",
            "docs/source/hidden.txt": "a\n",
        },
    )
    repo.write("docs/source/hidden.txt", "b\n")
    head = repo.commit("edit a file only quoted as text")
    assert _evaluate(repo, head, _snapshot("no_report")).changed == []


def test_include_extraction_respects_rst_syntax() -> None:
    text = """Intro::

    .. include:: literal-block.txt

.. code-block:: rst

   .. include:: code-example.txt

.. This comment mentions
   .. include:: commented.txt

.. note::

   .. include:: inside note.txt

.. only:: html

   .. include:: /from-root.txt
      :start-line: 2

.. include:: <isonum.txt>
"""
    assert gate.include_targets(text) == [
        ("include", "inside note.txt"),
        ("include", "/from-root.txt"),
    ]


@pytest.mark.parametrize("literal_first", [True, False])
def test_file_reached_literally_and_by_include_is_parsed(
    git_env, tmp_path, literal_first: bool
) -> None:
    """Reaching a file by literalinclude first must not stop it being parsed."""
    lines = [".. literalinclude:: shared.txt", ".. include:: wrapper.txt"]
    if not literal_first:
        lines.reverse()
    repo = _repo_including(
        tmp_path,
        "\n" + "\n\n".join(lines) + "\n",
        {
            "docs/source/wrapper.txt": ".. include:: shared.txt\n",
            "docs/source/shared.txt": ".. include:: commands.txt\n",
            "docs/source/commands.txt": "suews run\n",
        },
    )
    repo.write("docs/source/commands.txt", "suews run --verbose\n")
    head = repo.commit("edit the deepest include")
    assert _evaluate(repo, head, _snapshot("no_report")).changed == [GUIDE]


@pytest.mark.skipif(os.name == "nt", reason="symbolic links need POSIX git checkouts")
def test_symlinked_include_tracks_its_target(git_env, tmp_path) -> None:
    """A change to the file a linked include resolves to selects the page."""
    repo = _repo_including(
        tmp_path,
        "\n.. include:: fragment.txt\n",
        {"shared/actual.txt": "suews run\n"},
    )
    repo.git("checkout", "-q", "master")
    (repo.root / "docs/source/fragment.txt").symlink_to("../../shared/actual.txt")
    repo.base = repo.commit("link the fragment")
    repo.git("checkout", "-q", "-B", "pr")
    repo.write("shared/actual.txt", "suews run --verbose\n")
    head = repo.commit("edit the link target only")

    result = _evaluate(repo, head, _snapshot("signed_off", _signed_report(repo, head)))

    assert result.changed == [GUIDE]
    assert result_has(
        result, "report sources omit included files ['shared/actual.txt']"
    )
    assert not result_has(result, "docs/source/fragment.txt")


def test_include_path_with_spaces_selects_the_page(git_env, tmp_path) -> None:
    repo = _repo_including(
        tmp_path,
        "\n.. include:: fragments/install steps.txt\n",
        {"docs/source/fragments/install steps.txt": "pip install supy\n"},
    )
    repo.write("docs/source/fragments/install steps.txt", "uv pip install supy\n")
    head = repo.commit("edit a spaced include")
    assert _evaluate(repo, head, _snapshot("no_report")).changed == [GUIDE]


def test_page_renamed_out_of_rst_counts_as_deleted(git_env, tmp_path) -> None:
    repo = _make_repo(tmp_path)
    repo.git("mv", GUIDE, "docs/source/guide.md")
    head = repo.commit("convert guide to markdown")
    result = _evaluate(repo, head, _snapshot("no_report"))
    assert result.removed == [GUIDE]
    assert result.changed == []


def test_include_outside_docs_selects_the_page(git_env, tmp_path: Path) -> None:
    """A literalinclude of a repository file outside docs/source is a dependency."""
    repo = _make_repo(tmp_path)
    repo.git("checkout", "-q", "master")
    repo.write("src/example.py", "print(1)\n")
    repo.write(GUIDE, GUIDE_TEXT + "\n.. literalinclude:: ../../src/example.py\n")
    repo.base = repo.commit("guide shows a source file")
    repo.git("checkout", "-q", "-B", "pr")
    repo.write("src/example.py", "print(2)\n")
    head = repo.commit("edit the included source")
    result = _evaluate(repo, head, _snapshot("no_report"))
    assert result.changed == [GUIDE]


def test_page_blocked_after_compilation_keeps_its_compile_keys(pr) -> None:
    """A block during execution leaves an incomplete but valid report."""
    repo, head = pr
    report = _signed_report(repo, head)
    report["pages"][0].update(
        status="blocked", complete=False, blockers=["external service unavailable"]
    )
    report["verdict"] = "incomplete"
    result = _evaluate(repo, head, _snapshot("signed_off", report))
    assert result.passed, result.failures
    assert result.verdict == "incomplete"


def test_latest_report_wins_without_fallback(pr) -> None:
    """A malformed newer report is not rescued by an older valid one."""
    repo, head = pr
    snapshot = _snapshot("signed_off", _signed_report(repo, head))
    snapshot["comments"].append({
        "id": 12,
        "author": "contributor",
        "created_at": "2026-11-21T10:00:00Z",
        "updated_at": "2026-11-21T10:00:00Z",
        "body": _body('{"schema_version": 1, "mode": "pr",}'),
    })
    result = _evaluate(repo, head, snapshot)
    assert result_has(result, "report comment 12: the report is not valid JSON")


def _rehash(page: dict, value: str) -> None:
    """Set a page hash and keep its compile keys consistent with it."""
    page["page_hash"] = value
    for key in page["independent_cache_keys"]:
        key[0] = value
    page["cache_key"] = page["independent_cache_keys"][0]


NEW_FINDING = {**KNOWN, "id": "guide-F2", "classification": "new", "baseline_id": None}


@pytest.mark.parametrize(
    ("with_new", "mutate", "message"),
    [
        (False, lambda r: r.update(schema_version=2), "unsupported schema_version 2"),
        (True, lambda r: r.update(new_findings=3), "new_findings is 3"),
        (True, lambda r: r.update(verdict="no-new-findings"), "contradicts"),
        (
            False,
            lambda r: _rehash(r["pages"][0], "0" * 64),
            "page_hash does not",
        ),
        (False, lambda r: r["pages"][0].update(extra=1), "unknown fields ['extra']"),
        (
            False,
            lambda r: r["pages"][0]["sources"].clear(),
            "sources must be a non-empty",
        ),
        (False, lambda r: r["pages"][0].update(commit="HEAD"), "commit must be a full"),
        (
            False,
            lambda r: r["pages"][0]["independent_cache_keys"].pop(),
            "needs 2 independent compile keys",
        ),
        (
            False,
            lambda r: r["pages"][0].update(blockers=["service down"]),
            "cannot be complete",
        ),
        (False, lambda r: r["pages"][0].update(evidence=[]), "evidence must be a non"),
        (
            False,
            lambda r: r["pages"][0].update(evidence=[" "]),
            "evidence must be a non",
        ),
        (False, lambda r: r.update(schema_version=True), "unsupported schema_version"),
        (
            True,
            lambda r: r["pages"][0]["findings"][0].update(evidence=[]),
            "a finding must point to its evidence",
        ),
        (
            True,
            lambda r: r["pages"][0]["findings"][0].update(evidence=[""]),
            "evidence must be an array of non-blank strings",
        ),
        (
            False,
            lambda r: r["pages"][0].update(untested_scope=["branch B"]),
            "untested scope cannot be complete",
        ),
        (
            False,
            lambda r: r["pages"][0].update(status="no-executable-steps"),
            "no executable steps carries no compile keys",
        ),
        (
            False,
            lambda r: r["pages"][0]["independent_cache_keys"][1].__setitem__(
                0, "1" * 64
            ),
            "must start with the page_hash",
        ),
    ],
)
def test_malformed_report_fails(pr, with_new: bool, mutate, message: str) -> None:
    repo, head = pr
    report = _signed_report(repo, head, findings=[NEW_FINDING] if with_new else None)
    mutate(report)
    result = _evaluate(repo, head, _snapshot("signed_off", report))
    assert result_has(result, message), result.failures


BAD_VALUES = [[], {}, None, 0, True, "x", [[]], [{}]]


def _shape_paths(report: dict) -> list[tuple]:
    """Every key path in a report: top level, first page, first source, finding."""
    page = report["pages"][0]
    return [
        *((k,) for k in report),
        *(("pages", 0, k) for k in page),
        *(("pages", 0, "sources", 0, k) for k in page["sources"][0]),
        *(("pages", 0, "findings", 0, k) for k in page["findings"][0]),
        *(("pages", 0, "baseline", k) for k in page["baseline"]),
    ]


def test_malformed_types_never_crash_the_checker(pr, tmp_path: Path) -> None:
    """Any JSON value in any report field is a schema failure, never a crash."""
    repo, head = pr
    template = _signed_report(repo, head)
    for path in _shape_paths(template):
        for bad in BAD_VALUES:
            report = copy.deepcopy(template)
            target = report
            for step in path[:-1]:
                target = target[step]
            target[path[-1]] = bad
            errors = gate.validate_report(report)
            assert isinstance(errors, list), (path, bad)
            # The content checks run only on a schema-valid report, so the
            # full evaluation is needed where validation accepts the value,
            # and once per field for an unhashable value.
            if not errors or bad == []:
                result = _evaluate(repo, head, _snapshot("signed_off", report))
                assert isinstance(result.failures, list), (path, bad)
    nested = _snapshot("signed_off", "[" * 100_000 + "]" * 100_000)
    assert result_has(_evaluate(repo, head, nested), "not valid JSON")
    report = copy.deepcopy(template)
    report["verdict"] = []
    snapshot = tmp_path / "bad.json"
    snapshot.write_text(json.dumps(_snapshot("signed_off", report)), encoding="utf-8")
    code = gate.main([
        "--repo-root", str(repo.root), "--base", repo.base, "--head", head,
        "--snapshot", str(snapshot),
    ])  # fmt: skip
    assert code == 0


def test_duplicate_json_keys_are_rejected(pr) -> None:
    repo, head = pr
    payload = json.dumps(_signed_report(repo, head))
    payload = payload.replace('"mode": "pr"', '"mode": "pr", "mode": "pr"')
    result = _evaluate(repo, head, _snapshot("signed_off", payload))
    assert result_has(result, "duplicate keys")


# ---------------------------------------------------------------------------
# Trusted inputs
# ---------------------------------------------------------------------------


def test_maintainers_are_read_from_the_maintainers_section_only() -> None:
    text = (FIXTURES / "MAINTAINERS.md").read_text(encoding="utf-8")
    assert gate.parse_maintainers(text) == {"science-lead", "software-lead"}


def test_repository_maintainers_file_parses() -> None:
    """The real MAINTAINERS.md yields at least one maintainer handle."""
    handles = gate.parse_maintainers(
        (REPO_ROOT / "MAINTAINERS.md").read_text(encoding="utf-8")
    )
    assert handles


def test_maintainers_list_is_read_at_base_not_head(pr) -> None:
    """A PR cannot add its own labeller to MAINTAINERS.md."""
    repo, head = pr
    report_head = head
    repo.write(
        "MAINTAINERS.md",
        (FIXTURES / "MAINTAINERS.md")
        .read_text(encoding="utf-8")
        .replace("## Module owners", "- Extra (`@module-owner`).\n\n## Module owners"),
    )
    head = repo.commit("add maintainer")
    snapshot = _snapshot("label_by_module_owner", _signed_report(repo, report_head))
    result = _evaluate(repo, head, snapshot)
    assert result_has(result, "@module-owner, who is not a maintainer")


# ---------------------------------------------------------------------------
# Baseline entries and switch-on
# ---------------------------------------------------------------------------


def test_fixture_baseline_entries_are_valid() -> None:
    for path in sorted((FIXTURES / "baseline").rglob("*.json")):
        page = path.relative_to(FIXTURES / "baseline").as_posix()[: -len(".json")]
        entry = json.loads(path.read_text(encoding="utf-8"))
        assert gate.validate_baseline(entry, page) == [], path


def test_committed_baseline_entries_are_valid() -> None:
    """Every entry under dev-ref/docs-baseline/ (gh#2188) passes the schema."""
    root = REPO_ROOT / gate.BASELINE_DIR
    entries = sorted(root.rglob("*.json")) if root.is_dir() else []
    for path in entries:
        page = path.relative_to(root).as_posix()[: -len(".json")]
        entry = json.loads(path.read_text(encoding="utf-8"))
        assert gate.validate_baseline(entry, page) == [], path


@pytest.mark.parametrize(
    ("change", "message"),
    [
        ({"status": "blocked", "blocking_reason": None}, "blocked entry needs"),
        ({"page": "docs/source/x.rst"}, "expected 'docs/source/guide.rst'"),
        ({"sign_off": {"maintainer": "", "evidence": "x"}}, "sign_off"),
        ({"cache_key": None}, "exercised entry needs a cache_key"),
    ],
)
def test_invalid_baseline_entry_is_reported(change: dict, message: str) -> None:
    entry = json.loads(
        (FIXTURES / "baseline" / f"{GUIDE}.json").read_text(encoding="utf-8")
    )
    entry.update(change)
    errors = gate.validate_baseline(entry, GUIDE)
    assert any(message in e for e in errors), errors


def test_baseline_coverage_counts_hand_written_pages(git_env, tmp_path: Path) -> None:
    full = _make_repo(tmp_path / "full")
    empty = _make_repo(tmp_path / "empty", baselines=False)
    assert gate.baseline_coverage(gate.Git(full.root), full.base) == (2, [], [])
    assert gate.baseline_coverage(gate.Git(empty.root), empty.base) == (
        2,
        [GUIDE, OTHER],
        [],
    )


def _cli(repo: Repo, head: str, snapshot: dict, tmp_path: Path, *extra: str):
    path = tmp_path / "snapshot.json"
    path.write_text(json.dumps(snapshot), encoding="utf-8")
    return gate.main(
        [
            "--repo-root", str(repo.root),
            "--base", repo.base,
            "--head", head,
            "--snapshot", str(path),
            *extra,
        ]
    )  # fmt: skip


def test_report_only_mode_never_fails(pr, tmp_path: Path, capsys) -> None:
    """Before switch-on (gh#2188) a failing PR is reported, not blocked."""
    repo, head = pr
    assert _cli(repo, head, _snapshot("no_report"), tmp_path) == 0
    assert "WOULD FAIL (report-only)" in capsys.readouterr().out


def test_enforcing_mode_fails_and_passes(pr, tmp_path: Path) -> None:
    repo, head = pr
    signed = _snapshot("signed_off", _signed_report(repo, head))
    assert _cli(repo, head, _snapshot("no_report"), tmp_path, "--enforce") == 1
    assert _cli(repo, head, signed, tmp_path, "--enforce") == 0


def test_enforcing_requires_full_baseline_coverage(git_env, tmp_path: Path) -> None:
    repo = _make_repo(tmp_path, baselines=False)
    repo.write("src/module.py", "x = 1\n")
    head = repo.commit("code only")
    assert _cli(repo, head, _snapshot("no_report"), tmp_path) == 0
    assert _cli(repo, head, _snapshot("no_report"), tmp_path, "--enforce") == 1


def test_summary_is_ascii(pr) -> None:
    repo, head = pr
    text = gate.render(_evaluate(repo, head, _snapshot("no_report")), enforce=False)
    assert text.isascii()


# ---------------------------------------------------------------------------
# Workflow contract
# ---------------------------------------------------------------------------


def _workflow() -> dict:
    return yaml.safe_load(WORKFLOW.read_text(encoding="utf-8"))


def test_workflow_is_read_only_and_runs_on_label_events() -> None:
    wf = _workflow()
    triggers = wf[True] if True in wf else wf["on"]
    # pull_request_target runs the base branch's copy of this workflow, so a
    # pull request cannot edit the gate that judges it.
    assert set(triggers) == {"pull_request_target"}
    assert {"labeled", "unlabeled", "synchronize"} <= set(
        triggers["pull_request_target"]["types"]
    )
    assert set(wf["permissions"].values()) == {"read"}


def test_workflow_is_report_only_until_switch_on() -> None:
    """Switch-on is a maintainer's change after gh#2188, not a default."""
    assert _workflow()["env"]["EXERCISE_DOCS_GATE_ENFORCE"] == "false"


def test_workflow_runs_the_base_copy_of_the_checker() -> None:
    steps = _workflow()["jobs"]["exercise-docs-gate"]["steps"]
    checkouts = [
        s for s in steps if str(s.get("uses", "")).startswith("actions/checkout@")
    ]
    assert len(checkouts) == 1
    assert checkouts[0]["with"]["ref"] == "${{ github.event.pull_request.base.sha }}"
    assert checkouts[0]["with"]["persist-credentials"] is False
    for step in steps:
        if "uses" in step:
            assert re.fullmatch(r"[^@\s]+@[0-9a-f]{40}", step["uses"]), step["uses"]
        assert "${{" not in step.get("run", ""), step.get("name")


def test_checker_never_writes_to_github() -> None:
    """The check reads labels and comments; it never creates or applies them."""
    source = SCRIPT.read_text(encoding="utf-8")
    assert not re.search(r"--method|-X\b|POST|PATCH|PUT|DELETE", source)


@pytest.mark.skipif(shutil.which("git") is None, reason="git is required")
def test_script_runs_standalone(pr, tmp_path: Path) -> None:
    """The workflow calls the script with python3 directly (stdlib only)."""
    repo, head = pr
    snap = tmp_path / "snap.json"
    snap.write_text(json.dumps(_snapshot("no_report")), encoding="utf-8")
    proc = subprocess.run(
        [sys.executable, "-I", str(SCRIPT), "--repo-root", str(repo.root),
         "--base", repo.base, "--head", head, "--snapshot", str(snap)],
        capture_output=True, text=True, check=False, env=os.environ.copy(),
    )  # fmt: skip
    assert proc.returncode == 0, proc.stderr
    assert "::notice::" in proc.stdout
