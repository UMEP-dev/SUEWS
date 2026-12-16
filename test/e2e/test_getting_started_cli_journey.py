"""Execute the documented init -> validate -> run alternative and read its files."""

import hashlib
import json

import pytest
import yaml

pytestmark = [
    pytest.mark.physics,
    pytest.mark.core,
    pytest.mark.e2e,
    pytest.mark.contract("C-BALANCE", "C-VALID", "C-SAVE", "C-RESAMPLE"),
]

QUICK_START_CLI = (
    "suews init my_site",
    "suews validate my_site/sample_config.yml",
    "suews run my_site/updated_sample_config.yml",
)

_CHECK_SAVED_OUTPUT = r"""
import json
from pathlib import Path
import numpy as np
import pandas as pd

site = Path("my_site")
output = site / "Output"
data_file = output / "KCL1_2012_SUEWS_60.txt"
frame = pd.read_csv(data_file, sep=r"\s+")
units = json.loads(data_file.with_suffix(".txt.units.json").read_text(encoding="utf-8"))["columns"]
times = (
    pd.to_datetime(frame["Year"].astype(str), format="%Y")
    + pd.to_timedelta(frame["DOY"] - 1, unit="D")
    + pd.to_timedelta(frame["Hour"], unit="h")
    + pd.to_timedelta(frame["Min"], unit="min")
)
expected = pd.date_range("2012-01-01 01:00", "2013-01-01 00:00", freq="h")
assert len(frame) == len(expected) == 8784
pd.testing.assert_index_equal(pd.DatetimeIndex(times).as_unit("ns"), expected.as_unit("ns"))
assert frame.columns.is_unique
for name in ("QN", "QH"):
    values = frame[name].to_numpy()
    assert np.isfinite(values).all() and not np.isin(values, [-999, -9999]).any()
    assert np.ptp(values) > 1.0, f"{name} is constant or negligibly varying"
    assert units[name]["units"] == "W m-2"

# Written fluxes are SI rates, unlike the native per-step amounts. Recover
# each original hourly input amount, so unit or resampling errors cannot hide
# behind successful simulation and saving. 1e-6 mm covers TXT rounding only.
forcing = pd.read_csv(site / "Kc_2012_data_60.txt", sep=r"\s+")
assert len(forcing) == len(expected)
assert units["Rain"]["units"] == "kg m-2 s-1"
assert units["Rain"]["interval"] == "1 hour"
assert np.isfinite(frame["Rain"]).all() and (frame["Rain"] >= 0).all()
np.testing.assert_allclose(frame["Rain"] * 3600.0, forcing["rain"], rtol=0, atol=1e-6)
print("JOURNEY_RESULT_JSON " + json.dumps({
    "saved_rows": len(frame), "start": times.iloc[0].isoformat(),
    "end": times.iloc[-1].isoformat(),
    "forcing_rain_mm": float(forcing["rain"].sum()),
    "saved_rain_mm": float((frame["Rain"] * 3600.0).sum()),
    "max_hourly_rain_error_mm": float(np.abs(frame["Rain"] * 3600.0 - forcing["rain"]).max()),
}, sort_keys=True))
"""


def _sha256(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


@pytest.mark.slow(
    reason="One complete installed-CLI sample-year tutorial per selected wheel"
)
@pytest.mark.timeout(900)
def test_getting_started_cli_creates_and_consumes_real_artefacts(journey, tmp_path):
    workspace = tmp_path / "cli-user"
    workspace.mkdir()
    site = workspace / "my_site"
    manifest = json.loads(
        (journey.repo_root / "test/fixtures/user_journeys/manifest.json").read_text(
            encoding="utf-8"
        )
    )

    result = journey.run_cli(QUICK_START_CLI[0].split()[1:], cwd=workspace)
    assert result.returncode == 0, result.stdout + result.stderr
    assert {p.name for p in site.iterdir()} == {
        "sample_config.yml",
        "Kc_2012_data_60.txt",
    }
    source = site / "sample_config.yml"
    forcing = site / "Kc_2012_data_60.txt"
    for path in (source, forcing):
        reviewed_hash = hashlib.sha256(
            path.read_bytes().replace(b"\r\n", b"\n")
        ).hexdigest()
        assert reviewed_hash == manifest["package_files"]["sample_data/" + path.name]
    original = journey.snapshot(workspace)

    result = journey.run_cli(QUICK_START_CLI[1].split()[1:], cwd=workspace)
    assert result.returncode == 0, result.stdout + result.stderr
    validated = journey.snapshot(workspace)
    assert all(validated[name] == digest for name, digest in original.items())
    assert set(validated) - set(original) == {
        "my_site/report_sample_config.txt",
        "my_site/report_sample_config.json",
        "my_site/updated_sample_config.yml",
    }
    report = json.loads(
        (site / "report_sample_config.json").read_text(encoding="utf-8")
    )
    assert report["verdict"] == "run_ready", report
    assert not [
        finding for finding in report["findings"] if finding["severity"] == "ERROR"
    ]
    assert (site / "report_sample_config.txt").stat().st_size > 0
    updated = site / "updated_sample_config.yml"
    assert (
        yaml.safe_load(updated.read_text(encoding="utf-8"))["schema_version"]
        == journey.schema_version
    )
    assert not (site / "Output").exists()

    result = journey.run_cli(QUICK_START_CLI[2].split()[1:], cwd=workspace, timeout=840)
    assert result.returncode == 0, result.stdout + result.stderr
    after = journey.snapshot(workspace)
    assert all(after[name] == digest for name, digest in validated.items())
    assert set(after) - set(validated) == {
        "my_site/Output/",
        "my_site/Output/KCL1_2012_SUEWS_60.txt",
        "my_site/Output/KCL1_2012_SUEWS_60.txt.units.json",
        "my_site/Output/KCL_SUEWS_checkpoint.json",
        "my_site/Output/provenance.json",
    }
    provenance = json.loads(
        (site / "Output/provenance.json").read_text(encoding="utf-8")
    )
    assert provenance["config"]["sha256"] == _sha256(updated)
    assert provenance["config"]["schema_version"] == journey.schema_version
    assert provenance["forcing"]["files"][0]["sha256"] == _sha256(forcing)
    assert provenance["forcing"]["effective_n_rows"] == 105408
    assert provenance["period"]["clipped"] is False
    assert provenance["period"]["actual"] == {
        "start": "2012-01-01T00:05:00",
        "end": "2013-01-01T00:00:00",
        "n_timesteps": 105408,
    }
    assert provenance["output"]["frequency_s"] == 3600
    assert provenance["output"]["files"] == ["KCL1_2012_SUEWS_60.txt"]
    assert provenance["run"]["interface"] == "cli"
    checkpoint = json.loads(
        (site / "Output/KCL_SUEWS_checkpoint.json").read_text(encoding="utf-8")
    )
    assert checkpoint["last_timestamp"] == "2013-01-01T00:00:00"
    assert set(checkpoint["grid_states"]) == {"1"}

    checked = journey.run_python(_CHECK_SAVED_OUTPUT, cwd=workspace)
    assert checked.returncode == 0, checked.stdout + checked.stderr
    assert "JOURNEY_RESULT_JSON " in checked.stdout
    assert journey.snapshot(workspace) == after, "Reading saved results changed the run"
