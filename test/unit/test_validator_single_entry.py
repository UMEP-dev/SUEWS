"""How often each public validation route opens the configuration file.

The validator is meant to read a configuration once, at its entry, and every
check is meant to read that one result (gh#2671). This module pins, for each
public route, how many times the configuration file is opened. The guarantee
is the count: a new open fails the test, and so does a removed one until a line
is taken off the list. Which code makes each open is not asserted; the reasons
in ``EXTRA_OPENS`` are an inventory checked by review, and the recorded sites
are printed when the count is wrong.

What it sees, and what not:

- Opens are seen through CPython's ``open`` audit event, which ``open``,
  ``io.open``, ``Path.open``, ``Path.read_text`` and ``os.open`` raise. A path
  is matched after resolving it against the working directory, so an
  ``os.open`` relative to a ``dir_fd`` is not matched; opens made by native
  libraries or child processes raise no Python audit event and are not seen.
  Only opens of the configuration file in a reading mode count; reads of other
  files (forcing, reports) do not.
- The routes run on the sample configuration only, each with the options
  named in ``_run`` (``--forcing on`` and ``--format json`` for the command).
  A count pinned here may differ on other inputs or options.
- How often spellings are normalised is not measured here: that is held by the
  field-name ledger's guard (gh#2690).

Every route opens the file once: the library (with and without
``write_outputs``), the command and its dry runs (gh#2671, gh#2680).
"""

from __future__ import annotations

from collections.abc import Callable
from importlib.resources import files
import importlib.util
import os
from pathlib import Path
import re
import sys

from click.testing import CliRunner
from conftest import is_source_lane_only
import pytest

from supy.cmd.suews_cli import cli
from supy.data_model.validation import validate_config

pytestmark = [pytest.mark.unit, pytest.mark.cfg, pytest.mark.contract("C-VALID")]

_SAMPLE_DIR = files("supy") / "sample_data"
_FORCING_NAME = "Kc_2012_data_60.txt"
_CONFIG_NAME = "config.yml"

# Opens beyond the entry's one, per route. The command's entry is its input
# check, which reads the whole file and hands the text on; the dry runs use
# the same entry (gh#2680).
EXTRA_OPENS: dict[str, tuple[str, ...]] = {
    "library": (),
    "library_write_outputs": (),
    "command": (),
    "command_dev": (),
    "dry_run": (),
    "dry_run_apply": (),
    "dry_run_model_check": (),
    "single_file_library": (),
}

# What the library publishes with ``write_outputs=True``, beside its inputs.
_PUBLISHED = ["report_config.json", "report_config.txt", "updated_config.yml"]


class _Opens:
    """Counts opens of one file in a reading mode, through the audit hook."""

    def __init__(self, target: Path) -> None:
        self.target = target.resolve()
        self.sites: list[str] = []

    def note(self, path: object, mode: object, flags: object) -> None:
        if isinstance(path, int):
            return
        if isinstance(mode, str):
            reading = "r" in mode or "+" in mode
        else:
            reading = isinstance(flags, int) and (flags & os.O_ACCMODE) in {
                os.O_RDONLY,
                os.O_RDWR,
            }
        if reading and Path(os.fsdecode(path)).resolve() == self.target:
            self.sites.append(_nearest_supy_frame())


def _nearest_supy_frame() -> str:
    """Where in ``supy`` the open came from, for failure messages only."""
    frame = sys._getframe(2)
    while frame is not None:
        name = frame.f_code.co_filename.replace(os.sep, "/")
        if "/supy/" in name and "/test/" not in name:
            return f"{name.rsplit('/supy/', 1)[1]}:{frame.f_code.co_qualname}"
        frame = frame.f_back
    return "<outside supy>"


_ACTIVE: list[_Opens] = []
# Set while the hook itself runs, so opens it causes are not counted.
_IN_HOOK: set[bool] = set()


def _audit(event: str, args: tuple) -> None:
    if event != "open" or not _ACTIVE or _IN_HOOK:
        return
    _IN_HOOK.add(True)
    try:
        _ACTIVE[-1].note(*args)
    finally:
        _IN_HOOK.clear()


# An audit hook cannot be removed; it does nothing while no count is active.
sys.addaudithook(_audit)


def _expected_verdict() -> str:
    """The ``--forcing on`` verdict this environment can reach on the sample.

    ``run_ready`` needs the compiled backend; without it the backend check is
    skipped and the verdict stays ``config_runnable``.
    """
    if is_source_lane_only():
        return "config_runnable"
    has_bridge = any(
        (spec := importlib.util.find_spec(name)) is not None
        and spec.loader is not None
        and spec.origin is not None
        for name in ("supy.suews_bridge", "suews_bridge")
    )
    return "run_ready" if has_bridge else "config_runnable"


def _outputs(folder: Path) -> list[str]:
    return sorted(
        p.name for p in folder.iterdir() if p.name not in {_CONFIG_NAME, _FORCING_NAME}
    )


def _run(route: str, path: Path) -> tuple[str, list[str]]:
    """Run *route* on *path*; return how it ended and what it wrote."""
    if route == "single_file_library":
        from supy.cmd.validate_config import validate_single_file

        ok, _ = validate_single_file(path, {})
        return f"valid {ok}", _outputs(path.parent)
    if route.startswith("library"):
        report = validate_config(
            path, forcing="on", write_outputs=route == "library_write_outputs"
        )
        return report.verdict, _outputs(path.parent)
    args = ["validate", str(path), "--forcing", "on", "--format", "json"]
    if route == "command_dev":
        args += ["--mode", "dev"]
    elif route == "dry_run":
        args.append("--dry-run")
    elif route == "dry_run_apply":
        args += ["--dry-run", "--science-fixes", "apply"]
    elif route == "dry_run_model_check":
        args += ["-p", "C", "--dry-run"]
    result = CliRunner().invoke(cli, args)
    if result.exception is not None and not isinstance(result.exception, SystemExit):
        raise result.exception
    return f"exit {result.exit_code}", []


_EXPECTED_END: dict[str, Callable[[], tuple[str, list[str]]]] = {
    "library": lambda: (_expected_verdict(), []),
    "library_write_outputs": lambda: (_expected_verdict(), _PUBLISHED),
    "command": lambda: ("exit 0", []),
    "command_dev": lambda: ("exit 0", []),
    "dry_run": lambda: ("exit 0", []),
    "dry_run_apply": lambda: ("exit 0", []),
    "dry_run_model_check": lambda: ("exit 0", []),
    "single_file_library": lambda: ("valid True", []),
}


@pytest.mark.parametrize("route", tuple(_EXPECTED_END))
def test_each_public_route_opens_the_configuration_as_pinned(
    tmp_path: Path, route: str
) -> None:
    """A route opens the file once at its entry, plus only the opens listed."""
    (tmp_path / _FORCING_NAME).write_bytes((_SAMPLE_DIR / _FORCING_NAME).read_bytes())
    path = tmp_path / _CONFIG_NAME
    path.write_text(
        (_SAMPLE_DIR / "sample_config.yml").read_text(encoding="utf-8"),
        encoding="utf-8",
    )
    opens = _Opens(path)
    _ACTIVE.append(opens)
    try:
        ended = _run(route, path)
    finally:
        _ACTIVE.remove(opens)

    # A route that stops early would open the file less and pass.
    assert ended == _EXPECTED_END[route]()
    assert len(opens.sites) == 1 + len(EXTRA_OPENS[route]), opens.sites


def test_every_route_has_its_opens_and_its_end_pinned() -> None:
    """Dropping a route from either list cannot drop its test."""
    assert set(EXTRA_OPENS) == set(_EXPECTED_END)


def test_every_extra_open_names_its_issue() -> None:
    """Debt carries the number of the issue that removes it."""
    for reasons in EXTRA_OPENS.values():
        for reason in reasons:
            assert re.fullmatch(r"#[1-9][0-9]*: .+", reason), reason


@pytest.mark.parametrize("extra", [(), ("--mode", "dev")], ids=["public", "dev"])
def test_the_command_refuses_a_file_that_is_not_utf8_at_its_one_read(
    tmp_path: Path, extra: tuple[str, ...]
) -> None:
    """The input check reads the whole file once and refuses bad bytes there.

    Reading one character refused such a file only when the bad byte fell in
    the first block read; the whole read refuses it wherever it is, before
    anything is written.
    """
    import json  # noqa: PLC0415

    path = tmp_path / "bad.yml"
    path.write_bytes(b"name: x\n" + b"a: b\n" * 4000 + b"foo: \xff\xfe\n")
    opens = _Opens(path)
    _ACTIVE.append(opens)
    try:
        result = CliRunner().invoke(
            cli, ["validate", str(path), "--format", "json", *extra]
        )
    finally:
        _ACTIVE.remove(opens)

    assert result.exit_code != 0
    errors = json.loads(result.output)["errors"]
    assert [e.get("code") for e in errors] == ["invalid_input_file"]
    assert "utf-8" in errors[0]["message"]
    assert len(opens.sites) == 1, opens.sites
    assert sorted(p.name for p in tmp_path.iterdir()) == ["bad.yml"]
