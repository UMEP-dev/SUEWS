"""Force overlapping publication and rollback without scheduler sleeps."""

from contextlib import contextmanager
import errno
import multiprocessing
import os
from pathlib import Path
from unittest.mock import patch

import pytest

pytestmark = [
    pytest.mark.unit,
    pytest.mark.os_compat,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID", "C-ISOLATION"),
]


def _publisher(outputs, workspace, report_path, connection, fail=False, observe=False):
    """Run a real publisher, with pipe barriers around the injected fault."""
    from supy.data_model.validation.pipeline import orchestrator

    original_replace = os.replace

    def controlled_replace(source, destination):
        if fail and Path(source).name == "publish_2":
            raise OSError("injected publication failure")
        original_replace(source, destination)
        if fail and Path(source).name == "publish_1":
            connection.send("partial")
            if not connection.poll(60) or connection.recv() != "continue":
                raise TimeoutError("publication control was not released")

    # The contender first probes the *real* native lock non-blockingly. Its
    # contention message proves it reached a held lock; elapsed time is not
    # used as evidence that it was blocked. It then waits normally.
    if os.name == "nt":
        import msvcrt

        native_lock = msvcrt.locking

        def observed_lock(fd, operation, length):
            if operation != msvcrt.LK_LOCK:
                return native_lock(fd, operation, length)
            try:
                native_lock(fd, msvcrt.LK_NBLCK, length)
            except OSError as exc:
                if exc.errno not in (errno.EACCES, errno.EAGAIN, errno.EDEADLK):
                    raise
                connection.send("waiting")
                while True:
                    try:
                        native_lock(fd, operation, length)
                        break
                    except OSError as retry:
                        if retry.errno != errno.EDEADLK:
                            raise
            connection.send("locked")

        lock_patch = patch.object(msvcrt, "locking", observed_lock if observe else native_lock)
    else:
        import fcntl

        native_lock = fcntl.flock

        def observed_lock(fd, operation):
            if operation != fcntl.LOCK_EX:
                return native_lock(fd, operation)
            try:
                native_lock(fd, operation | fcntl.LOCK_NB)
            except BlockingIOError:
                connection.send("waiting")
                native_lock(fd, operation)
            connection.send("locked")

        lock_patch = patch.object(fcntl, "flock", observed_lock if observe else native_lock)

    try:
        with patch.object(os, "replace", controlled_replace), lock_patch:
            orchestrator._publish_abc_outputs(outputs, workspace, report_path)
        connection.send("published")
    except Exception as exc:
        connection.send((type(exc).__name__, str(exc)))
    finally:
        connection.close()


def _receive(connection):
    assert connection.poll(60), "publisher did not reach its next control point"
    return connection.recv()


def _staged_outputs(directory, workspace, stem, generation, suffix=".yml"):
    workspace.mkdir()
    outputs = {}
    for name in (f"updated_{stem}{suffix}", f"report_{stem}.txt", f"report_{stem}.json"):
        source = workspace / name
        source.write_bytes(f"{generation}: {name}\n".encode())
        outputs[directory / name] = source
    return outputs


@pytest.mark.parametrize("suffix", [".yml", ".yaml"])
def test_publication_serialises_rollback_but_other_inputs_progress(tmp_path, suffix):
    """The failed publisher rolls back before its waiting successor can publish.

    Also cover different input extensions sharing canonical report names.
    A third, independent report publishes while the first still holds its lock.
    """
    context = multiprocessing.get_context("spawn")
    report_path = tmp_path / "report_sample.txt"
    older_workspace = tmp_path / "older"
    newer_workspace = tmp_path / "newer"
    independent_workspace = tmp_path / "independent"
    older = _staged_outputs(tmp_path, older_workspace, "sample", "older")
    newer = _staged_outputs(tmp_path, newer_workspace, "sample", "newer", suffix)
    independent = _staged_outputs(tmp_path, independent_workspace, "other", "other")
    initial = {}
    for destination in dict.fromkeys([*older, *newer]):
        initial[destination] = f"initial: {destination.name}\n".encode()
        destination.write_bytes(initial[destination])

    processes = []
    connections = []

    def start(outputs, workspace, report, **kwargs):
        parent, child = context.Pipe()
        process = context.Process(
            target=_publisher,
            args=(outputs, workspace, report, child),
            kwargs=kwargs,
        )
        process.start()
        child.close()
        processes.append(process)
        connections.append(parent)
        return parent

    try:
        old_connection = start(older, older_workspace, report_path, fail=True)
        assert _receive(old_connection) == "partial"
        assert report_path.read_bytes() == older[report_path].read_bytes()

        new_connection = start(newer, newer_workspace, report_path, observe=True)
        assert _receive(new_connection) == "waiting"
        # No backup may be taken from the older invocation's partial output.
        assert not list(newer_workspace.glob("previous_*"))

        other_connection = start(
            independent, independent_workspace, tmp_path / "report_other.txt"
        )
        assert _receive(other_connection) == "published"
        assert all(path.read_bytes() == source.read_bytes() for path, source in independent.items())

        old_connection.send("continue")
        assert _receive(old_connection) == ("OSError", "injected publication failure")
        assert _receive(new_connection) == "locked"
        assert _receive(new_connection) == "published"
        assert all(path.read_bytes() == source.read_bytes() for path, source in newer.items())
        assert (newer_workspace / "previous_1").read_bytes() == initial[report_path]
        assert all(source.is_file() for source in older.values())
        if suffix == ".yaml":
            old_yaml = tmp_path / "updated_sample.yml"
            assert old_yaml.read_bytes() == initial[old_yaml]
        for process in processes:
            process.join(60)
            assert process.exitcode == 0
    finally:
        for process in processes:
            if process.is_alive():
                process.terminate()
            process.join(10)
        for connection in connections:
            connection.close()


@pytest.mark.parametrize("failure", [KeyboardInterrupt, OSError])
def test_publication_rollback_handles_interrupt_and_partial_restore_failure(
    tmp_path, failure
):
    """Best-effort rollback covers BaseException and never masks the original error."""
    from supy.data_model.validation.pipeline import orchestrator

    report_path = tmp_path / "report_sample.txt"
    workspace = tmp_path / "workspace"
    outputs = _staged_outputs(tmp_path, workspace, "sample", "candidate")
    initial = {}
    for destination in outputs:
        initial[destination] = f"initial: {destination.name}\n".encode()
        destination.write_bytes(initial[destination])

    original_replace = os.replace

    def fail_on_third(source, destination):
        if Path(source).name == "publish_2":
            raise failure("simulated failure")
        if Path(source).name == "previous_1":
            raise OSError("simulated rollback failure on report")
        original_replace(source, destination)

    with (
        patch.object(os, "replace", fail_on_third),
        pytest.raises(failure, match="simulated failure") as exc_info,
    ):
        orchestrator._publish_abc_outputs(outputs, workspace, report_path)

    # First published destination (updated_sample.yml) was still restored even
    # though restoring the second destination raised OSError, and the partial
    # rollback failure was surfaced as an exception note.
    yaml_dest = tmp_path / "updated_sample.yml"
    json_dest = tmp_path / "report_sample.json"
    assert yaml_dest.read_bytes() == initial[yaml_dest]
    assert json_dest.read_bytes() == initial[json_dest]
    notes = getattr(exc_info.value, "__notes__", ())
    assert any(
        str(report_path) in note and "simulated rollback failure on report" in note
        for note in notes
    ), notes


def test_publication_rollback_restores_destination_interrupted_on_replace_or_unlink(
    tmp_path,
):
    """An interrupt right after os.replace or unlink still restores that destination."""
    from supy.data_model.validation.pipeline import orchestrator

    # Case 1: real os.replace completes on publish_1, then KeyboardInterrupt fires.
    report_path = tmp_path / "report_sample.txt"
    workspace = tmp_path / "workspace_replace"
    outputs = _staged_outputs(tmp_path, workspace, "sample", "candidate")
    initial = {}
    for destination in outputs:
        initial[destination] = f"initial: {destination.name}\n".encode()
        destination.write_bytes(initial[destination])

    original_replace = os.replace

    def interrupt_right_after_replace(source, destination):
        original_replace(source, destination)
        if Path(source).name == "publish_1":
            raise KeyboardInterrupt("interrupted right after os.replace")

    with (
        patch.object(os, "replace", interrupt_right_after_replace),
        pytest.raises(KeyboardInterrupt, match="interrupted right after os.replace"),
    ):
        orchestrator._publish_abc_outputs(outputs, workspace, report_path)

    for destination, content in initial.items():
        assert destination.read_bytes() == content

    # Case 2: real unlink removes stale YAML (source is None), then KeyboardInterrupt fires.
    workspace_unlink = tmp_path / "workspace_unlink"
    unlink_outputs = _staged_outputs(tmp_path, workspace_unlink, "sample", "rejected")
    yaml_dest = tmp_path / "updated_sample.yml"
    unlink_outputs[yaml_dest] = None

    original_unlink = Path.unlink

    def interrupt_right_after_unlink(self, missing_ok=False):
        original_unlink(self, missing_ok=missing_ok)
        if self == yaml_dest:
            raise KeyboardInterrupt("interrupted right after unlink")

    with (
        patch.object(Path, "unlink", interrupt_right_after_unlink),
        pytest.raises(KeyboardInterrupt, match="interrupted right after unlink"),
    ):
        orchestrator._publish_abc_outputs(unlink_outputs, workspace_unlink, report_path)

    for destination, content in initial.items():
        assert destination.read_bytes() == content


def _publication_failure_with_rollback_note(*_args, **_kwargs):
    error = OSError(errno.EIO, "injected publication failure")
    error.add_note("Rollback failed for /outputs/report_sample.txt: simulated restore failure")
    raise error


@pytest.mark.parametrize("out_format", ["table", "json"])
def test_output_error_names_unrestored_outputs_in_both_cli_renderers(
    tmp_path, monkeypatch, out_format
):
    """A rollback failure note reaches the user, naming the output left unrestored."""
    import importlib.resources
    import json

    from click.testing import CliRunner

    import supy
    from supy.cmd.suews_cli import cli
    from supy.data_model.validation.pipeline import orchestrator

    source = tmp_path / "sample.yml"
    source.write_text(
        (importlib.resources.files(supy) / "sample_data" / "sample_config.yml")
        .read_text(encoding="utf-8"),
        encoding="utf-8",
    )
    # The command publishes through publish(), which hands the final
    # replacement to _publish_abc_outputs.
    monkeypatch.setattr(
        orchestrator, "_publish_abc_outputs", _publication_failure_with_rollback_note
    )

    result = CliRunner().invoke(
        cli, ["validate", str(source), "--format", out_format]
    )

    assert result.exit_code == 1, result.output
    assert "Traceback" not in result.output
    if out_format == "json":
        envelope = json.loads(result.stdout)
        # The publication failure follows the report's own findings.
        (failure,) = [
            e for e in envelope["errors"] if e["code_name"] == "FILE_WRITE_ERROR"
        ]
        assert failure == envelope["errors"][-1]
        assert failure["message"].startswith(
            "Validation could not finish: the outputs could not be written: "
        )
        _assert_one_report_holds_the_failure(envelope, failure)
        message = failure["message"]
    else:
        assert "Readiness: incomplete" in result.stdout
        message = result.stdout

    def squash(text):
        # Rich may wrap long table-mode lines; compare without whitespace.
        return "".join(text.split())

    assert squash("injected publication failure") in squash(message)
    assert squash(
        "Rollback failed for /outputs/report_sample.txt: simulated restore failure"
    ) in squash(message), message


def test_output_error_message_carries_rollback_notes():
    """ABCOutputError keeps the publication error's notes in its message."""
    from supy.data_model.validation.pipeline.orchestrator import ABCOutputError

    error = OSError("injected publication failure")
    error.add_note("Rollback failed for /outputs/updated_sample.yml: denied")
    wrapped = ABCOutputError(error, Path("/evidence"))
    assert str(wrapped) == (
        "injected publication failure; "
        "Rollback failed for /outputs/updated_sample.yml: denied"
    )
    assert str(ABCOutputError(OSError("plain"), Path("/evidence"))) == "plain"


@pytest.mark.parametrize("another_run", [False, True])
@pytest.mark.parametrize("failing", ["publish_0", "publish_1", "publish_2"])
def test_failed_publication_leaves_the_outputs_as_they_were(
    tmp_path, failing, another_run
):
    """Whichever file fails, no output of the failed run stays beside the input.

    What counts is what lies there once the lock is held: another run may have
    published while this one waited.
    """
    from supy.data_model.validation.pipeline import orchestrator

    workspace = tmp_path / "workspace"
    outputs = _staged_outputs(tmp_path, workspace, "sample", "candidate")
    before = dict.fromkeys(outputs, b"another run\n") if another_run else {}
    original_replace = os.replace

    @contextmanager
    def lock(_report_path):
        for destination, content in before.items():
            destination.write_bytes(content)
        yield

    def fail_one(source, destination):
        if Path(source).name == failing:
            raise OSError("injected publication failure")
        original_replace(source, destination)

    with (
        patch.object(orchestrator, "_abc_publication_lock", lock),
        patch.object(os, "replace", fail_one),
        pytest.raises(OSError, match="injected publication failure"),
    ):
        orchestrator._publish_abc_outputs(
            outputs, workspace, tmp_path / "report_sample.txt"
        )

    assert {path: path.read_bytes() for path in outputs if path.exists()} == before
    assert all(source.is_file() for source in outputs.values())


def _report(user_yaml, phases, document):
    """A report of *user_yaml* made for publishing, with *document* as its YAML."""
    from supy.data_model.validation.engine import PublishedDocument
    from supy.data_model.validation.pipeline.report_schema import ValidationReport

    return ValidationReport(
        phases=list(phases),
        _source_path=user_yaml.resolve(),
        _render_requested=True,
        _document=None if document is None else PublishedDocument(document, ("A",)),
    )


def _publish(directory, document="model: {}\n"):
    """Publish a run of ``sample.yml`` in *directory* and return the result."""
    from supy.data_model.validation.pipeline.orchestrator import publish
    from supy.data_model.validation.pipeline.report_schema import PhaseReport

    user_yaml = directory / "sample.yml"
    user_yaml.write_text("model: {}\n", encoding="utf-8")
    return publish(_report(user_yaml, [PhaseReport(phase="A")], document))


def test_directory_in_place_of_an_output_keeps_the_staged_files(tmp_path):
    """A directory where an output belongs fails the write before any file is replaced."""
    from supy.cmd.validate_render import envelope_code
    from supy.data_model.validation.pipeline.orchestrator import ABCOutputError

    blocked = tmp_path / "report_sample.json"
    blocked.mkdir()

    result = _publish(tmp_path)

    assert not result.written
    assert isinstance(result.exception, ABCOutputError)
    assert "report_sample.json" in result.failure.message
    assert envelope_code(result.failure)["code_name"] == "FILE_WRITE_ERROR"
    names = {"updated_sample.yml", "report_sample.txt", "report_sample.json"}
    assert blocked.is_dir()
    assert not any((tmp_path / name).is_file() for name in names)
    assert names <= {path.name for path in result.evidence_dir.iterdir()}


def test_failed_cleanup_still_reports_the_published_outputs(tmp_path):
    """A leftover working directory is a warning: the outputs are already in place."""
    from supy.data_model.validation.pipeline import orchestrator

    with patch.object(orchestrator.shutil, "rmtree", side_effect=OSError("in use")):
        result = _publish(tmp_path)

    assert result.cleanup_issue.code == "validator.cleanup_warning"
    assert result.cleanup_issue.rule_id == "cleanup_warning"
    assert result.cleanup_issue.message.startswith("in use")
    assert result.evidence_dir.is_dir()
    assert result.yaml_path.read_text(encoding="utf-8") == "model: {}\n"
    assert result.report_path.is_file()


def test_linked_outputs_are_replaced_without_touching_their_targets(tmp_path):
    """An output name that links elsewhere must not turn a run into a write there."""
    target = tmp_path / "notes.txt"
    target.write_text("user notes\n", encoding="utf-8")
    links = [tmp_path / "updated_sample.yml", tmp_path / "report_sample.txt"]
    try:
        for link in links:
            link.symlink_to(target)
    except OSError as exc:
        pytest.skip(f"Symlinks unavailable on this platform: {exc}")

    _publish(tmp_path)

    assert target.read_text(encoding="utf-8") == "user notes\n"
    assert not any(link.is_symlink() for link in links)


def test_run_without_a_document_removes_the_previous_updated_yaml(tmp_path):
    """With no document to publish, the previous updated YAML goes."""
    published = _publish(tmp_path).yaml_path
    assert published.is_file()

    result = _publish(tmp_path, document=None)

    assert result.yaml_path is None
    assert not published.exists()
    assert result.report_path.is_file()


def test_report_paths_name_only_files_that_outlive_the_run(tmp_path):
    """The phases point at published files, never at staged copies (gh#1467)."""
    from supy.data_model.validation.pipeline.orchestrator import publish
    from supy.data_model.validation.pipeline.report_schema import PhaseReport

    user_yaml = tmp_path / "sample.yml"
    user_yaml.write_text("model: {}\n", encoding="utf-8")
    first = PhaseReport(phase="A", yaml_in=str(user_yaml))
    later = PhaseReport(phase="B", yaml_in=str(tmp_path / "staged.yml"))
    report = _report(user_yaml, [first, later], "model: {}\n")

    assert publish(report).written

    # Only the first check reads the user's file, and only a check that
    # produced a document names the updated YAML.
    assert [phase.yaml_in for phase in report.phases] == [str(user_yaml), None]
    assert [phase.yaml_out for phase in report.phases] == [
        str(tmp_path / "updated_sample.yml"),
        None,
    ]
    for phase in report.phases:
        assert phase.text_report_path == str(tmp_path / "report_sample.txt")
        assert phase.json_report_path == str(tmp_path / "report_sample.json")


def test_command_reports_a_failed_cleanup_as_a_cleanup_warning(tmp_path, monkeypatch):
    """The full command lists a workspace it could not remove as cleanup_warning."""
    import importlib.resources
    import json

    from click.testing import CliRunner

    import supy
    from supy.cmd.suews_cli import cli
    from supy.data_model.validation.pipeline import orchestrator

    source = tmp_path / "sample.yml"
    source.write_text(
        (importlib.resources.files(supy) / "sample_data" / "sample_config.yml")
        .read_text(encoding="utf-8"),
        encoding="utf-8",
    )
    real_rmtree = orchestrator.shutil.rmtree

    def rmtree(path, *args, **kwargs):
        if Path(path).name.startswith(".suews-validate-"):
            raise OSError("in use")
        return real_rmtree(path, *args, **kwargs)

    monkeypatch.setattr(orchestrator.shutil, "rmtree", rmtree)

    result = CliRunner().invoke(
        cli, ["validate", "--forcing", "off", "--format", "json", str(source)]
    )

    assert result.exit_code == 0, result.output
    envelope = json.loads(result.stdout)
    (cleanup,) = [w for w in envelope["warnings"] if w["rule_id"] == "cleanup_warning"]
    assert cleanup["issue_code"] == "validator.cleanup_warning"
    assert cleanup["message"].startswith("in use")
    assert envelope["warnings"][-1] == cleanup
    assert Path(envelope["data"]["evidence_dir"]).is_dir()
    assert Path(envelope["data"]["report_file"]).is_file()


# --- independent counter-examples (CX<n>, reviewer of the #3047 sections) ----


def _sample_source(directory):
    import importlib.resources  # ruff: ignore[import-outside-top-level]

    import supy  # ruff: ignore[import-outside-top-level]

    source = directory / "sample.yml"
    source.write_text(
        (importlib.resources.files(supy) / "sample_data" / "sample_config.yml")
        .read_text(encoding="utf-8"),
        encoding="utf-8",
    )
    return source


def _full_command_json(source, *options):
    import json  # ruff: ignore[import-outside-top-level]

    from click.testing import CliRunner  # ruff: ignore[import-outside-top-level]

    from supy.cmd.suews_cli import cli  # ruff: ignore[import-outside-top-level]

    result = CliRunner().invoke(
        cli,
        ["validate", "--forcing", "off", "--format", "json", *options, str(source)],
    )
    return result.exit_code, json.loads(result.stdout)


@pytest.mark.parametrize("name", ["stored", "stored.txt", "stored.yml", "stored.YAML"])
def test_updated_document_for_a_link_can_be_checked_again(tmp_path, name):
    """The link supplies the accepted name and the target supplies the directory."""
    folder = tmp_path / "real"
    folder.mkdir()
    target = _sample_source(folder).rename(folder / name)
    original = target.read_bytes()
    link = tmp_path / "my site.yml"
    try:
        link.symlink_to(target)
    except OSError as exc:
        pytest.skip(f"Symlinks unavailable on this platform: {exc}")
    # A different input called stored.txt.yml would already own this name.
    other = folder / f"updated_{name}.yml"
    other.write_text("other site\n", encoding="utf-8")

    code, envelope = _full_command_json(link)
    assert code == 0, envelope
    updated = Path(envelope["data"]["updated_yaml"])
    assert updated.parent == folder.resolve()
    if target.suffix.lower() in {".yml", ".yaml"}:
        assert updated.name == f"updated_{name}"
    else:
        assert updated.name == f"updated-{name}.yml"
    again, result = _full_command_json(updated, "--dry-run")

    assert again == 0, result
    assert other.read_text(encoding="utf-8") == "other site\n"
    assert link.is_symlink() and target.read_bytes() == original


def test_linked_document_refused_on_a_later_run_loses_only_its_updated_yaml(tmp_path):
    target = _sample_source(tmp_path).rename(tmp_path / "stored.txt")
    link = tmp_path / "my site.yaml"
    try:
        link.symlink_to(target)
    except OSError as exc:
        pytest.skip(f"Symlinks unavailable on this platform: {exc}")
    notes = tmp_path / "updated_stored.txt"
    notes.write_text("notes\n", encoding="utf-8")
    code, first = _full_command_json(link)
    assert code == 0, first
    updated = Path(first["data"]["updated_yaml"])
    assert updated.is_file()

    target.write_text("schema_version: '9999.1'\n", encoding="utf-8")
    code, second = _full_command_json(link)

    assert code == 1, second
    assert second["data"]["updated_yaml"] is None
    assert not updated.exists()
    assert notes.read_text(encoding="utf-8") == "notes\n"
    assert link.is_symlink()


@pytest.mark.parametrize(
    ("target_name", "output_name"),
    [("site.yml", "updated_site.yml"), ("stored", "updated-stored.yml")],
)
@pytest.mark.parametrize("refused", [False, True])
def test_the_updated_document_must_not_replace_the_input_link(
    tmp_path, target_name, output_name, refused
):
    target = _sample_source(tmp_path).rename(tmp_path / target_name)
    if refused:
        target.write_text("schema_version: '9999.1'\n", encoding="utf-8")
    original = target.read_bytes()
    link = tmp_path / output_name
    try:
        link.symlink_to(target)
    except OSError as exc:
        pytest.skip(f"Symlinks unavailable on this platform: {exc}")

    code, result = _full_command_json(link)

    assert code != 0
    assert result["data"]["updated_yaml"] is None
    assert result["data"]["verdict"] == "incomplete"
    assert link.is_symlink() and target.read_bytes() == original
    assert not list(tmp_path.glob(".suews-validate-*"))
    assert not list(tmp_path.glob("report_*"))


def _assert_one_report_holds_the_failure(envelope, failure):
    """The envelope's report is the run after publishing, *failure* included once.

    ``data.verdict``, ``data.validation_report`` and ``data.findings`` read
    the same report, so none of them shows the run before publishing.
    """
    data = envelope["data"]
    finding = {key: failure[key] for key in ("code", "rule_id", "message")}
    finding["code"] = failure["issue_code"]
    for findings in (data["findings"], data["validation_report"]["findings"]):
        matches = [
            f for f in findings if f["rule_id"] == "pipeline_exception"
        ]
        assert [
            {key: f[key] for key in ("code", "rule_id", "message")} for f in matches
        ] == [finding]
    assert data["validation_report"]["verdict"] == "incomplete"
    assert data["validation_report"]["overall_status"] == "FAILED"
    assert data["verdict"] == "incomplete"
    assert [e for e in envelope["errors"] if e["rule_id"] == "pipeline_exception"] == [
        failure
    ]


def test_counter_example_cx18_a_rendering_failure_is_1001_not_2003(
    tmp_path, monkeypatch
):
    """CX18: a report that cannot be rendered is pipeline_exception 1001.

    The run is incomplete and the entry gives the error; the earlier outputs
    are as they were.
    """
    from supy.data_model.validation.pipeline import renderers  # ruff: ignore[import-outside-top-level]

    source = _sample_source(tmp_path)
    assert _full_command_json(source)[0] == 0
    names = ("updated_sample.yml", "report_sample.txt", "report_sample.json")
    before = {name: (tmp_path / name).read_bytes() for name in names}

    def boom(*_args, **_kwargs):
        raise RuntimeError("injected rendering failure")

    monkeypatch.setattr(renderers, "render_text_report", boom)
    code, envelope = _full_command_json(source)

    assert code == 1
    failures = [e for e in envelope["errors"] if e["rule_id"] == "pipeline_exception"]
    assert [(e["code"], e["code_name"]) for e in failures] == [(1001, "VALIDATION_FAILED")]
    assert "injected rendering failure" in failures[0]["message"]
    assert failures[0]["message"].startswith(
        "Validation could not finish: publishing the outputs failed: RuntimeError: "
    )
    _assert_one_report_holds_the_failure(envelope, failures[0])
    assert envelope["data"]["report_file"] is None
    assert {name: (tmp_path / name).read_bytes() for name in names} == before


def test_counter_example_cx19a_a_failed_cleanup_is_not_pipeline_exception(
    tmp_path, monkeypatch
):
    """CX19a: a workspace left after publishing is cleanup_warning only; not incomplete."""
    from supy.data_model.validation.pipeline import orchestrator  # ruff: ignore[import-outside-top-level]

    source = _sample_source(tmp_path)
    real_rmtree = orchestrator.shutil.rmtree

    def rmtree(path, *args, **kwargs):
        if Path(path).name.startswith(".suews-validate-"):
            raise OSError("in use")
        return real_rmtree(path, *args, **kwargs)

    monkeypatch.setattr(orchestrator.shutil, "rmtree", rmtree)
    code, envelope = _full_command_json(source)

    assert code == 0
    entries = envelope["errors"] + envelope["warnings"]
    assert [e["rule_id"] for e in entries if e["rule_id"] == "cleanup_warning"] == [
        "cleanup_warning"
    ]
    assert not [e for e in entries if e["rule_id"] == "pipeline_exception"]
    assert envelope["data"]["verdict"] != "incomplete"


# --- a document refused at entry still gets its reports (master behaviour) ---

_SAMPLE_SCHEMA_LINE = "schema_version: '2026.6.dev34'\n"
_REFUSED_AT_ENTRY = {
    "recursive alias": (
        lambda sample: "model: &m\n  self: *m\n",
        "invalid_document",
        "recursive alias",
    ),
    "unsupported schema_version": (
        lambda sample: sample.replace(
            _SAMPLE_SCHEMA_LINE, "schema_version: '9999.1'\n", 1
        ),
        "schema_version",
        "9999.1",
    ),
}


@pytest.mark.parametrize("case", sorted(_REFUSED_AT_ENTRY))
def test_a_document_refused_at_entry_rewrites_the_reports_and_removes_the_old_yaml(
    tmp_path, case
):
    """A refused document replaces an earlier run's reports; its updated YAML goes.

    The document parses as YAML, so the reports say why it was refused, and
    no earlier passing report or ``updated_<name>.yml`` is left beside it.
    """
    import json  # ruff: ignore[import-outside-top-level]

    edit, rule_id, fact = _REFUSED_AT_ENTRY[case]
    source = _sample_source(tmp_path)
    sample = source.read_text(encoding="utf-8")
    assert _SAMPLE_SCHEMA_LINE in sample
    code, clean = _full_command_json(source)
    assert code == 0, clean
    updated = Path(clean["data"]["updated_yaml"])
    report_txt = Path(clean["data"]["report_file"])
    report_json = report_txt.with_suffix(".json")
    assert updated.is_file()

    source.write_text(edit(sample), encoding="utf-8")
    code, envelope = _full_command_json(source)

    assert code == 1, envelope
    (refusal,) = [e for e in envelope["errors"] if e["rule_id"] == rule_id]
    assert fact in refusal["message"]
    assert envelope["data"]["report_file"] == str(report_txt)
    assert envelope["data"]["updated_yaml"] is None
    assert not updated.exists()
    written = json.loads(report_json.read_text(encoding="utf-8"))
    assert written["verdict"] == envelope["data"]["validation_report"]["verdict"]
    assert [f["rule_id"] for f in written["findings"]] == [
        f["rule_id"] for f in envelope["data"]["findings"]
    ]
    assert fact in report_txt.read_text(encoding="utf-8")


@pytest.mark.parametrize(
    ("old", "new", "options", "rule_id"),
    [
        ("model:\n", "model: content: [unclosed\n", (), "yaml_parse_error"),
        (
            "    stebbs:\n      enabled: false\n",
            "    stebbs:\n      enabled: true\n",
            ("--stop-on-error",),
            "experimental_features",
        ),
    ],
    ids=["no YAML", "refused scheme"],
)
def test_a_run_that_stops_at_once_leaves_the_earlier_outputs_as_they_were(
    tmp_path, old, new, options, rule_id
):
    """Nothing was checked, so nothing is written, and an earlier run's files stay."""
    source = _sample_source(tmp_path)
    assert _full_command_json(source)[0] == 0
    names = ("updated_sample.yml", "report_sample.txt", "report_sample.json")
    before = {name: (tmp_path / name).read_bytes() for name in names}

    text = source.read_text(encoding="utf-8")
    assert text.count(old) == 1
    source.write_text(text.replace(old, new), encoding="utf-8")
    code, envelope = _full_command_json(source, *options)

    assert code == 1
    assert [e["rule_id"] for e in envelope["errors"]] == [rule_id]
    assert envelope["data"]["report_file"] is None
    assert {name: (tmp_path / name).read_bytes() for name in names} == before
