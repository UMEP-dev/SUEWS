"""``suews validate`` finds what the snapshot says that ``validate_config`` finds.

``test/unit/test_validator_parity.py`` asks the library. The command also probes the
compiled engine, so this file needs a build.
"""

import json

from click.testing import CliRunner
import pytest
from validator_parity_corpus import load_snapshot, record_of, write_case

from supy.cmd.validate_config import cli

pytestmark = [
    pytest.mark.native,
    pytest.mark.os_compat,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID"),
]


@pytest.mark.parametrize(
    ("case", "way", "options", "verdict"),
    [
        # Only the engine can tell that nothing keeps the sample from running.
        ("sample", "suggest", [], "run_ready"),
        ("stebbs_on", "dev", ["--mode", "dev"], "run_ready"),
        ("stebbs_on", "apply", ["--science-fixes", "apply"], "cannot_run"),
    ],
)
def test_the_command_finds_what_the_library_finds(
    case, way, options, verdict, tmp_path
):
    path = write_case(case, tmp_path)

    run = CliRunner().invoke(cli, [str(path), "--format", "json", *options])

    found = record_of(json.loads(run.stdout)["data"]["validation_report"])
    assert found["issues"] == load_snapshot()[case][way]["issues"]
    assert found["verdict"] == verdict
    assert run.exit_code == (0 if verdict == "run_ready" else 1)
