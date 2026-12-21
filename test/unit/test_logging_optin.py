"""Opt-in file logging: importing/using supy must not create supy.log.

Regression guard for the opt-in file-logging behaviour. Historically
``supy._env`` attached a ``TimedRotatingFileHandler`` at import time that
eagerly ``touch()``-ed an empty log file (historically ``SuPy.log``) in the
current working directory the instant any heavy submodule was imported. File
logging is now opt-in: a file is written only when the user sets
``SUPY_LOG_DIR`` / ``SUPY_LOGFILE`` or calls :func:`supy.enable_file_logging`,
and even then it is created only on the first emitted record (``delay=True``).

Import-time behaviour is exercised in clean subprocesses because ``_env`` is
imported only once per interpreter; an in-process test cannot observe the
first import.
"""

import os
import subprocess
import sys

import pytest

pytestmark = [
    pytest.mark.unit,
    pytest.mark.os_compat,
    pytest.mark.util,
    pytest.mark.contract("C-API"),
]

LOG_FILE = "supy.log"


def _run(code, cwd, extra_env=None):
    """Run ``code`` in a clean subprocess with the opt-in env vars stripped."""
    env = dict(os.environ)
    env.pop("SUPY_LOGFILE", None)
    env.pop("SUPY_LOG_DIR", None)
    if extra_env:
        env.update(extra_env)
    return subprocess.run(
        [sys.executable, "-c", code],
        cwd=str(cwd),
        env=env,
        capture_output=True,
        text=True,
        check=False,
    )


def test_no_logfile_on_import_and_use(tmp_path):
    """Importing supy and logging must not create supy.log without opt-in."""
    code = (
        "import supy\n"
        "_ = supy.util\n"  # forces _env import via a heavy submodule
        "from supy._env import logger_supy\n"  # direct _env import
        "logger_supy.info('hello without opt-in')\n"
        "print('OK')\n"
    )
    res = _run(code, tmp_path)
    assert res.returncode == 0, res.stderr
    assert "OK" in res.stdout
    assert not (tmp_path / LOG_FILE).exists(), (
        f"{LOG_FILE} must not be created merely by importing/using supy; "
        f"stderr={res.stderr}"
    )
    assert not any(p.name.lower() == LOG_FILE for p in tmp_path.iterdir()), (
        f"No {LOG_FILE} (any casing) should be created on import; "
        f"entries={[p.name for p in tmp_path.iterdir()]}"
    )


def test_enable_file_logging_is_delayed(tmp_path):
    """enable_file_logging() attaches a handler but defers file creation."""
    code = (
        "from pathlib import Path\n"
        "import supy\n"
        "log_path = supy.enable_file_logging()\n"
        "assert log_path.name == 'supy.log', f'expected supy.log, got {log_path.name!r}'\n"
        "assert not Path('supy.log').exists(), 'delay=True: no file before first write'\n"
        "from supy._env import logger_supy\n"
        "logger_supy.info('hello from regression test')\n"
        "assert Path('supy.log').exists(), 'file must appear after first INFO write'\n"
        "print('OK')\n"
    )
    res = _run(code, tmp_path)
    assert res.returncode == 0, res.stderr
    assert "OK" in res.stdout
    assert LOG_FILE in [p.name for p in tmp_path.iterdir()]
    assert "hello from regression test" in (tmp_path / LOG_FILE).read_text(
        encoding="utf-8"
    )


def test_env_var_opt_in_writes_to_requested_dir(tmp_path):
    """SUPY_LOG_DIR routes the log file into the requested directory only."""
    log_dir = tmp_path / "logs"
    code = (
        "from pathlib import Path\n"
        "import supy\n"
        "from supy._env import logger_supy\n"  # env var read at _env import
        f"log_dir = Path({str(log_dir)!r})\n"
        "assert not (log_dir / 'supy.log').exists(), "
        "'delay=True: no file before first write'\n"
        "logger_supy.info('hello from env opt-in')\n"
        "print('OK')\n"
    )
    res = _run(code, tmp_path, extra_env={"SUPY_LOG_DIR": str(log_dir)})
    assert res.returncode == 0, res.stderr
    assert "OK" in res.stdout
    assert (log_dir / LOG_FILE).exists(), res.stderr
    assert LOG_FILE in [p.name for p in log_dir.iterdir()]
    assert "hello from env opt-in" in (log_dir / LOG_FILE).read_text(encoding="utf-8")
    # The current working directory must stay clean (any casing).
    assert not any(p.name.lower() == LOG_FILE for p in tmp_path.iterdir()), (
        f"CWD must stay clean; entries={[p.name for p in tmp_path.iterdir()]}"
    )


def test_enable_file_logging_directory_targets_use_lowercase_default(tmp_path):
    """Directory targets passed to enable_file_logging() write lowercase supy.log."""
    existing_dir = tmp_path / "existing"
    existing_dir.mkdir()
    trailing_dir = tmp_path / "new_dir"
    code = (
        "from pathlib import Path\n"
        "import supy\n"
        "from supy._env import logger_supy\n"
        f"existing_dir = Path({str(existing_dir)!r})\n"
        f"trailing_arg = {f'{trailing_dir}/'!r}\n"
        "p1 = supy.enable_file_logging(existing_dir)\n"
        "assert p1.name == 'supy.log', f'expected supy.log, got {p1.name!r}'\n"
        "assert p1.parent.resolve() == existing_dir.resolve()\n"
        "assert not (existing_dir / 'supy.log').exists()\n"
        "logger_supy.info('hello existing dir')\n"
        "supy.disable_file_logging()\n"
        "p2 = supy.enable_file_logging(trailing_arg)\n"
        "assert p2.name == 'supy.log', f'expected supy.log, got {p2.name!r}'\n"
        f"assert p2.parent.resolve() == Path({str(trailing_dir)!r}).resolve()\n"
        "assert not (p2.parent / 'supy.log').exists()\n"
        "logger_supy.info('hello trailing dir')\n"
        "supy.disable_file_logging()\n"
        "print('OK')\n"
    )
    res = _run(code, tmp_path)
    assert res.returncode == 0, res.stderr
    assert "OK" in res.stdout
    assert LOG_FILE in [p.name for p in existing_dir.iterdir()]
    assert "hello existing dir" in (existing_dir / LOG_FILE).read_text(encoding="utf-8")
    assert LOG_FILE in [p.name for p in trailing_dir.iterdir()]
    assert "hello trailing dir" in (trailing_dir / LOG_FILE).read_text(encoding="utf-8")


def test_logfile_path_expands_user():
    """A leading ``~`` in the log path is expanded to the home directory."""
    from supy._env import _coerce_logfile_path

    resolved = str(_coerce_logfile_path("~/supy_logtest_dir/run.log"))
    assert "~" not in resolved
    assert resolved.startswith(os.path.expanduser("~"))
    assert resolved.endswith("run.log")
