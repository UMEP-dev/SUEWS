"""Readiness agrees with execution: ``check_readiness()`` versus ``run()`` (#2367, #2456).

``SUEWSSimulation.check_readiness()`` promises ``run_ready`` only for what
``run()`` will accept. These witnesses need the compiled backend because the
readiness verdict probes it (``backend_readiness``, blocking here) and because
``run()`` checks it before the configuration boundary.
"""

from __future__ import annotations

import copy
from importlib import import_module
from importlib.resources import files
import json
from pathlib import Path

from click.testing import CliRunner
import pytest
import yaml

import supy
from supy import SUEWSSimulation
from supy.cmd.validate_config import cli as validate_cli
from supy.data_model import RefValue
from supy.data_model.core import SUEWSConfig
from supy.data_model.validation.engine import ValidationEngine
from supy.data_model.validation.readiness import clear_simulation_validation_cache

pytestmark = [
    pytest.mark.native,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID", "C-API"),
]

ENGINE_CONTRACT = "C.CONFIG_CONSISTENCY.ENGINE_CONTRACT"
DYOHM_LAMBDA_C = "PHYSICS.DYOHM_LAMBDA_C_POSITIVE"


def _load_sample_dict() -> dict:
    text = (files("supy") / "sample_data" / "sample_config.yml").read_text(
        encoding="utf-8"
    )
    return yaml.safe_load(text)


def _copy_sample_case(dest_dir: Path, data: dict) -> Path:
    dest_dir.mkdir(parents=True, exist_ok=True)
    for item in (files("supy") / "sample_data").iterdir():
        if item.is_file():
            (dest_dir / item.name).write_bytes(item.read_bytes())
    cfg_path = dest_dir / "sample_config.yml"
    cfg_path.write_text(
        yaml.safe_dump(data, default_flow_style=False, sort_keys=False),
        encoding="utf-8",
    )
    return cfg_path


def _building_dyohm(method: int, lambda_c: float) -> dict:
    data = _load_sample_dict()
    # Readable token plus the flat OHMIncQF switch, valid for the CLI's
    # JSON-schema check as well.
    data["model"]["physics"]["storage_heat"] = {6: "dyohm", 8: "dyohm_building"}[method]
    data["model"]["physics"]["ohm_inc_qf"] = "exclude"
    data["sites"][0]["properties"]["lambda_c"] = {"value": lambda_c}
    return data


def _lambda_c_errors(report) -> list:
    return [e for e in report.errors if "lambda_c" in e.message]


def test_check_readiness_run_period_and_blocking_backend(
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    """``run_period`` and the blocking ``backend_readiness`` probe on a live simulation."""
    sim = SUEWSSimulation.from_sample_data()

    # Control: the bundled case is run-ready with every runtime rule completed.
    ready = sim.check_readiness()
    assert ready.verdict == "run_ready", [(e.rule_id, e.code) for e in ready.errors]
    statuses = {r["rule_id"]: r["status"] for r in ready.rule_evaluations}
    for rid in ("run_period", "forcing_data", "restart_readiness", "backend_readiness"):
        assert statuses[rid] == "completed", rid

    # run_period: a period outside the forcing blocks readiness under its own id.
    outside = sim.check_readiness(start_date="2030-01-01", end_date="2030-02-01")
    assert outside.verdict == "cannot_run"
    assert [(e.rule_id, e.code, e.legacy_code) for e in outside.errors] == [
        ("run_period", "run_period", "A.FORCING.RUN_PERIOD")
    ]

    # backend_readiness: blocking for a simulation (unlike validate_config).
    run_rust = import_module("supy._run_rust")

    def _unavailable() -> object:
        raise RuntimeError("backend deliberately unavailable")

    monkeypatch.setattr(run_rust, "_check_rust_available", _unavailable)
    no_backend = sim.check_readiness()
    assert no_backend.verdict == "cannot_run"
    assert [(e.rule_id, e.code, e.legacy_code) for e in no_backend.errors] == [
        ("backend_readiness", "backend_readiness", "C.RUNTIME.BACKEND_UNAVAILABLE")
    ]
    assert "deliberately unavailable" in no_backend.errors[0].message


# 23.7 CPU-s test body on the Linux cp312 reference runner (PR #2467 CI metrics).
@pytest.mark.medium
def test_building_dyohm_zero_lambda_c_is_not_ready_and_does_not_run(
    tmp_path: Path,
) -> None:
    """Building DyOHM with ``lambda_c = 0`` fails readiness exactly where ``run()`` fails.

    The schema allows ``lambda_c >= 0`` (default 0, unused by other storage-heat
    methods), and the Rust engine rejects ``lambda_c <= 0`` for methods 6 and 8.
    Before the execution-boundary guard, cold-start readiness reported
    ``config_runnable`` for this configuration while ``run()`` failed inside
    the engine.
    """
    # One loop rather than parametrize: run() is called, and parametrised
    # simulation runs are reserved for the physics lane
    # (scripts/lint/check_test_markers.py, parametrised_simulation).
    for method in (6, 8):
        bad = _building_dyohm(method, 0.0)

        # Python API, in-memory mapping and YAML path.
        rep_dict = supy.validate_config(copy.deepcopy(bad))
        assert rep_dict.verdict == "cannot_run"
        assert [e.raw_code for e in _lambda_c_errors(rep_dict)] == [DYOHM_LAMBDA_C], [
            (e.code, e.legacy_code, e.message) for e in rep_dict.errors
        ]
        cfg_path = _copy_sample_case(tmp_path / f"bad_{method}", bad)
        rep_path = supy.validate_config(cfg_path)
        assert rep_path.verdict == "cannot_run"
        assert [e.raw_code for e in _lambda_c_errors(rep_path)] == [DYOHM_LAMBDA_C]

        # CLI --dry-run.
        res = CliRunner().invoke(
            validate_cli, ["--dry-run", "--format", "json", str(cfg_path)]
        )
        assert res.exit_code == 1, res.output
        envelope = json.loads(res.stdout)
        assert envelope["data"]["verdict"] == "cannot_run"
        assert [
            (e["site_index"], e["issue_code"], e.get("legacy_code"), e["schema_path"])
            for e in envelope["errors"]
        ] == [(0, "dyohm_storage_inputs", DYOHM_LAMBDA_C, "sites[0].properties.lambda_c")]

        # The schema contract itself is unchanged: loading and serialising still work.
        cfg = SUEWSConfig.from_dict(copy.deepcopy(bad))
        assert cfg.to_df_state() is not None
        with pytest.raises(
            ValueError, match=r"lambda_c \(0\.0\) must be greater than 0"
        ):
            cfg.validate_for_engine()

        # SUEWSSimulation: a SUEWSConfig update runs validate_for_engine() and
        # refuses it; YAML and dict updates only run serialisation checks (as for
        # every engine contract), so readiness and run() must refuse it instead.
        sim = SUEWSSimulation.from_sample_data()
        with pytest.raises(ValueError, match="lambda_c"):
            sim.update_config(SUEWSConfig.from_dict(copy.deepcopy(bad)))
        for update in (cfg_path, copy.deepcopy(bad)):
            deferred = SUEWSSimulation.from_sample_data()
            deferred.update_config(update, auto_load_forcing=False)
            errors = _lambda_c_errors(deferred.check_readiness())
            # gh#2681: the runtime engine-contract finding merges into the
            # catalogue finding by (rule_id, path) so the fault is reported once.
            assert [e.raw_code for e in errors] == [DYOHM_LAMBDA_C]
            with pytest.raises(ValueError, match="lambda_c"):
                deferred.run()

        # ... and a live mutation that bypasses update_config is caught by both
        # check_readiness() and run(), with the same message.
        sim.update_config(SUEWSConfig.from_dict(_building_dyohm(method, 3.0)))
        assert not [e for e in sim.check_readiness().errors if "lambda_c" in e.message]
        # object.__setattr__ deliberately bypasses validate_assignment: this is
        # the post-construction mutation the engine boundary must still catch.
        object.__setattr__(  # ruff: ignore[unnecessary-dunder-call]
            sim.config.sites[0].properties, "lambda_c", RefValue(0.0)
        )
        readiness = sim.check_readiness()
        assert readiness.verdict == "cannot_run"
        # gh#2681: the live engine guard merges into the catalogue finding by
        # (rule_id, path) and agrees with run(), reporting the fault once.
        errors = _lambda_c_errors(readiness)
        assert [e.code for e in errors] == ["dyohm_storage_inputs"]
        assert [e.raw_code for e in errors] == [DYOHM_LAMBDA_C]
        readiness_messages = [e.message for e in errors]
        with pytest.raises(ValueError, match="lambda_c") as run_err:
            sim.run()
        assert readiness_messages == [str(run_err.value)]


def _ehc(data: dict) -> None:
    data["model"]["physics"]["storage_heat"] = {"value": 5}
    # Replacing the storage family drops include_qf; retain the authored core choice.
    data["model"]["physics"]["ohm_inc_qf"] = "exclude"
    data["model"]["physics"]["ehc_surface_coupling"] = {"value": 1}


def _stebbs_storage(data: dict) -> None:
    # STEBBS storage heat (7) needs SPARTACUS and no DyOHM building surface.
    physics = data["model"]["physics"]
    physics["stebbs"]["enabled"] = True
    physics["storage_heat"] = "stebbs"
    physics["ohm_inc_qf"] = "exclude"
    physics["net_radiation"] = {"value": 1001}
    props = data["sites"][0]["properties"]
    land_cover = props["land_cover"]
    bldgs_sfr = land_cover["bldgs"]["sfr"]["value"]
    land_cover["paved"]["sfr"]["value"] = round(
        land_cover["paved"]["sfr"]["value"] + bldgs_sfr, 6
    )
    land_cover["bldgs"]["sfr"]["value"] = 0.0
    layers = props["vertical_layers"]
    layers["building_frac"]["value"] = [0.0, 0.0, 0.0]


def test_zero_lambda_c_stays_valid_when_building_dyohm_is_off() -> None:
    """``lambda_c = 0`` (the schema default) stays valid for OHM, EHC and STEBBS storage heat.

    The Rust engine accepts ``lambda_c = 0`` for STEBBS with DyOHM-free
    buildings too, so the guard must not reach method 7.
    """
    for label, select in (("ohm", None), ("ehc", _ehc), ("stebbs", _stebbs_storage)):
        data = _load_sample_dict()
        if select is not None:
            select(data)
        data["sites"][0]["properties"]["lambda_c"] = {"value": 0.0}
        report = supy.validate_config(data, mode="dev")
        assert report.verdict == "config_runnable", (label, report.errors)
        assert not _lambda_c_errors(report), label
        SUEWSConfig.from_dict(data).validate_for_engine()


def test_run_enforces_catalogue_and_caches_by_hash_end_to_end(
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    """End-to-end ``SUEWSSimulation.run()`` enforces blocking catalogue rules and caches by hash (#2623)."""
    clear_simulation_validation_cache()

    # 1. Blocking catalogue issue that SUEWSConfig + validate_for_engine allow is refused by run().
    bad = _load_sample_dict()
    bad["sites"][0]["properties"]["z"] = {"value": 5.0}
    sim_bad = SUEWSSimulation.from_sample_data()
    forcing_short = sim_bad.forcing.df.iloc[:6].copy()
    sim_bad.update_config(bad, auto_load_forcing=False)
    sim_bad.update_forcing(forcing_short)
    assert supy.validate_config(sim_bad.config, mode="dev").verdict == "cannot_run"
    with pytest.raises(ValueError, match=r"forcing_height|forcing height"):
        sim_bad.run(
            start_date=forcing_short.index[0],
            end_date=forcing_short.index[-1],
            n_jobs=1,
        )

    # 2. Valid short run executes the catalogue once and hits the hash cache on repeat.
    clear_simulation_validation_cache()
    validate_calls: list[int] = []
    orig_validate = ValidationEngine.validate

    def _counting_validate(self, *args, **kwargs):
        validate_calls.append(1)
        return orig_validate(self, *args, **kwargs)

    monkeypatch.setattr(ValidationEngine, "validate", _counting_validate)

    sim_ok = SUEWSSimulation.from_sample_data()
    sim_ok.update_forcing(forcing_short)
    sim_ok.run(
        start_date=forcing_short.index[0],
        end_date=forcing_short.index[-1],
        n_jobs=1,
    )
    sim_ok.reset()
    sim_ok.run(
        start_date=forcing_short.index[0],
        end_date=forcing_short.index[-1],
        n_jobs=1,
    )
    assert len(validate_calls) == 1
