"""Tests for typed SUEWS restart checkpoints."""

import importlib
import json
from pathlib import Path

import pandas as pd
import pytest

from supy.data_model.core.physics_written import respell_options
from supy.suews_checkpoint import SUEWSCheckpoint
from supy.suews_sim import SUEWSSimulation

pytestmark = [pytest.mark.physics, pytest.mark.contract("C-RESTART", "C-SEQUENCE")]

SAMPLE_BUILDING_DYOHM_PROFILE_INDEX = 70
TIMESTEPS_PER_DAY = 288
TIMER_SENSITIVE_OUTPUTS = {
    ("SUEWS", "QS"),
    ("SUEWS", "T2"),
    ("debug", "dqndt"),
}


def _run_loaded(sim, **kwargs):
    """Run exactly the forcing loaded on ``sim``.

    The short-sample YAML requests the whole of January 2012 and these tests
    load windows of hours from it, so bound the run to the window explicitly
    instead of relying on a silent clip, which ``run()`` now rejects.
    """
    index = sim.forcing.index
    return sim.run(start_date=index[0], end_date=index[-1], **kwargs)


def _checkpoint_payload(state_schema_version=1):
    """Build the smallest current-version envelope needed by API validation tests."""
    return {
        "checkpoint_schema_version": 5,
        "timer": {
            "dt_since_start": 600,
            "tstep": 300,
        },
        "state": {
            "schema_version": state_schema_version,
            "members": {},
        },
    }


def test_checkpoint_json_roundtrip(tmp_path):
    """Checkpoint files preserve typed Rust state by grid ID."""
    payload = _checkpoint_payload(state_schema_version=3)
    payload["state"]["members"] = {"demo_state": {"value": 1}}
    checkpoint = SUEWSCheckpoint.from_grid_states(
        {1: json.dumps(payload)},
        last_timestamp=pd.Timestamp("2012-01-01 00:55:00"),
    )

    path = checkpoint.to_file(tmp_path / "site_SUEWS_checkpoint.json")
    loaded = SUEWSCheckpoint.from_file(path)

    assert loaded.grid_states.keys() == {1}
    assert json.loads(loaded.grid_states[1]) == payload
    assert loaded.checkpoint_schema_version == 5
    assert loaded.state_schema_version == 3
    assert loaded.last_timestamp == "2012-01-01T00:55:00"


def test_run_stores_non_empty_checkpoint(short_sample_sim):
    """_run_loaded(SUEWSSimulation) exposes Rust state_json as a checkpoint."""
    sim = short_sample_sim()
    forcing = sim.forcing.df.iloc[:12]
    sim.update_forcing(forcing)

    output = _run_loaded(sim)

    assert isinstance(sim.checkpoint, SUEWSCheckpoint)
    assert output.checkpoint == sim.checkpoint
    assert sim.checkpoint.grid_states
    assert sim.checkpoint.checkpoint_schema_version == 5
    assert sim.checkpoint.last_timestamp == forcing.index.max().isoformat()
    checkpoint_payload = json.loads(next(iter(sim.checkpoint.grid_states.values())))
    # DyOHM derives its day boundary from the elapsed timer (gh#2333).
    assert checkpoint_payload["timer"] == {
        "dt_since_start": 3900,
        "tstep": 300,
    }


def test_checkpoint_continuation_calls_rust_state_path(short_sample_sim, monkeypatch):
    """Continuation from checkpoint uses the Rust state bridge API."""
    rust_module = importlib.import_module("supy._run_rust")
    sim1 = short_sample_sim()
    forcing = sim1.forcing.df.iloc[:24]
    sim1.update_forcing(forcing.iloc[:12])
    _run_loaded(sim1)

    calls = {"count": 0}
    bridge_module = rust_module._check_rust_available()
    original = bridge_module.run_suews_into

    def wrapped_run_suews_into(*args, **kwargs):
        # The sixth argument is the checkpoint state JSON (None for a fresh run).
        state_json = args[5] if len(args) > 5 else kwargs.get("state_json")
        if state_json is not None:
            calls["count"] += 1
        return original(*args, **kwargs)

    monkeypatch.setattr(
        bridge_module,
        "run_suews_into",
        wrapped_run_suews_into,
    )

    sim2 = SUEWSSimulation.from_checkpoint(sim1.config, sim1.checkpoint)
    sim2.update_forcing(forcing.iloc[12:24])
    _run_loaded(sim2)

    assert calls["count"] >= 1


def test_checkpoint_continuation_restores_legacy_null_marker(short_sample_sim):
    """A legacy null state value is restored as a NaN sentinel."""
    sim_first = short_sample_sim()
    forcing = sim_first.forcing.df.iloc[:24]
    sim_first.update_forcing(forcing.iloc[:12])
    _run_loaded(sim_first)

    dict_grid_states = {
        grid_id: json.loads(state_json)
        for grid_id, state_json in sim_first.checkpoint.grid_states.items()
    }
    first_grid_id = next(iter(dict_grid_states))
    dict_grid_states[first_grid_id]["state"]["members"]["heat_state"]["values"][
        SAMPLE_BUILDING_DYOHM_PROFILE_INDEX
    ] = None
    checkpoint = SUEWSCheckpoint.from_grid_states(
        dict_grid_states,
        last_timestamp=sim_first.checkpoint.last_timestamp,
    )

    sim_second = SUEWSSimulation.from_checkpoint(sim_first.config, checkpoint)
    sim_second.update_forcing(forcing.iloc[12:24])

    output = _run_loaded(sim_second)

    assert not output.df.empty


def test_checkpoint_continuation_reports_invalid_value_path(short_sample_sim):
    """An unsupported state value reports its exact checkpoint path."""
    sim_first = short_sample_sim()
    forcing = sim_first.forcing.df.iloc[:24]
    sim_first.update_forcing(forcing.iloc[:12])
    _run_loaded(sim_first)

    dict_grid_states = {
        grid_id: json.loads(state_json)
        for grid_id, state_json in sim_first.checkpoint.grid_states.items()
    }
    first_grid_id = next(iter(dict_grid_states))
    dict_grid_states[first_grid_id]["state"]["members"]["atm_state"]["values"][0] = (
        "NaN"
    )
    checkpoint = SUEWSCheckpoint.from_grid_states(
        dict_grid_states,
        last_timestamp=sim_first.checkpoint.last_timestamp,
    )

    sim_second = SUEWSSimulation.from_checkpoint(sim_first.config, checkpoint)
    sim_second.update_forcing(forcing.iloc[12:24])

    with pytest.raises(
        RuntimeError,
        match=(
            r"invalid checkpoint state value at members\.atm_state\.values\[0\]: "
            r"expected a JSON number or null NaN marker, found string"
        ),
    ):
        _run_loaded(sim_second)


@pytest.mark.parametrize(
    ("member", "legacy_version", "legacy_len"),
    [
        ("ohm_state", 1, 53),
        ("ohm_state", 2, 751),
        ("ohm_state", 4, 752),
        ("ohm_state", 5, 54),
        ("snow_state", 1, 79),
    ],
)
def test_checkpoint_continuation_rejects_legacy_member_schemas(
    short_sample_sim, member, legacy_version, legacy_len
):
    """Legacy OHM_STATE v1/v2/v4/v5 and SNOW_STATE v1 checkpoint members are rejected."""
    sim_first = short_sample_sim()
    forcing = sim_first.forcing.df.iloc[:24]
    sim_first.update_forcing(forcing.iloc[:12])
    _run_loaded(sim_first)

    dict_grid_states = {
        grid_id: json.loads(state_json)
        for grid_id, state_json in sim_first.checkpoint.grid_states.items()
    }
    first_grid_id = next(iter(dict_grid_states))
    dict_grid_states[first_grid_id]["state"]["members"][member] = {
        "schema_version": legacy_version,
        "values": [0.0] * legacy_len,
    }
    checkpoint = SUEWSCheckpoint.from_grid_states(
        dict_grid_states,
        last_timestamp=sim_first.checkpoint.last_timestamp,
    )

    sim_second = SUEWSSimulation.from_checkpoint(sim_first.config, checkpoint)
    sim_second.update_forcing(forcing.iloc[12:24])

    with pytest.raises(RuntimeError, match="invalid state payload"):
        _run_loaded(sim_second)


def test_checkpoint_continuation_rejects_pre_243_hydro_state(short_sample_sim):
    """A hydro_state v1 member (nine-slot wuday_id layout) is refused (gh#243, BR-06).

    The Python boundary names the layout change and the remedy; the Rust
    decoder refuses the same payload if the Python check is bypassed.
    """
    sim_first = short_sample_sim()
    forcing = sim_first.forcing.df.iloc[:24]
    sim_first.update_forcing(forcing.iloc[:12])
    _run_loaded(sim_first)

    dict_grid_states = {
        grid_id: json.loads(state_json)
        for grid_id, state_json in sim_first.checkpoint.grid_states.items()
    }
    first_grid_id = next(iter(dict_grid_states))
    hydro = dict_grid_states[first_grid_id]["state"]["members"]["hydro_state"]
    assert hydro["schema_version"] == 2
    # v1 base layout: 10*nsurf + 34 values, i.e. 104 for seven surfaces.
    hydro["schema_version"] = 1
    hydro["values"] = [0.0] * 104
    checkpoint = SUEWSCheckpoint.from_grid_states(
        dict_grid_states,
        last_timestamp=sim_first.checkpoint.last_timestamp,
    )

    with pytest.raises(ValueError, match=r"hydro_state schema version 1.*gh#243"):
        checkpoint.validate_for_continuation()
    with pytest.raises(ValueError, match=r"hydro_state schema version 1"):
        SUEWSSimulation.from_checkpoint(sim_first.config, checkpoint)

    run_rust = importlib.import_module("supy._run_rust")
    rust_bridge = run_rust._check_rust_available()
    forcing_flat = (
        run_rust._prepare_forcing_block(forcing.iloc[12:24]).reshape(-1).tolist()
    )
    with pytest.raises(RuntimeError, match="invalid state payload"):
        rust_bridge.run_suews_with_state(
            run_rust.config_to_engine_yaml(sim_first.config),
            forcing_flat,
            12,
            json.dumps(dict_grid_states[first_grid_id]),
        )


def test_external_checkpoint_matches_continuous_run_across_day_boundary(
    short_sample_sim,
):
    """External continuation matches the continuous run exactly across a 24-hour boundary."""
    sim_full = short_sample_sim()
    forcing = sim_full.forcing.df.iloc[:300]
    sim_full.update_forcing(forcing)
    output_full = _run_loaded(sim_full)

    sim_first = short_sample_sim()
    sim_first.update_forcing(forcing.iloc[:TIMESTEPS_PER_DAY])
    _run_loaded(sim_first)

    sim_second = SUEWSSimulation.from_checkpoint(
        sim_first.config,
        sim_first.checkpoint,
    )
    sim_second.update_forcing(forcing.iloc[TIMESTEPS_PER_DAY:])
    output_second = _run_loaded(sim_second)

    expected_second = output_full.df.loc[output_second.df.index]
    assert TIMER_SENSITIVE_OUTPUTS.issubset(output_second.df.columns)
    pd.testing.assert_frame_equal(
        output_second.df,
        expected_second,
        check_exact=True,
    )


def test_site_without_buildings_continues_with_spartacus_and_ehc(short_sample_sim):
    """The saved building temperature stays usable without roofs and walls."""
    config = short_sample_sim().config.model_dump(exclude_none=True, mode="json")
    respell_options(config)
    config["model"]["physics"].update(
        net_radiation={"spartacus": {"ldown": "air"}}, storage_heat="ehc"
    )
    site = config["sites"][0]["properties"]
    cover = site["land_cover"]
    cover["paved"]["sfr"]["value"] += cover["bldgs"]["sfr"]["value"]
    cover["bldgs"]["sfr"]["value"] = 0.0
    site["vertical_layers"]["building_frac"]["value"] = [0.0, 0.0, 0.0]

    def run(source, forcing):
        source.update_forcing(forcing)
        return _run_loaded(source).df

    sim_full, sim_first = SUEWSSimulation(config), SUEWSSimulation(config)
    forcing = short_sample_sim().forcing.df.iloc[:48]
    df_full = run(sim_full, forcing)
    run(sim_first, forcing.iloc[:24])
    sim_second = SUEWSSimulation.from_checkpoint(sim_first.config, sim_first.checkpoint)
    df_second = run(sim_second, forcing.iloc[24:])

    pd.testing.assert_frame_equal(
        df_second, df_full.loc[df_second.index], check_exact=True
    )


def test_chunked_run_matches_uninterrupted_run_across_day_boundary(short_sample_sim):
    """Internal one-day chunks match an uninterrupted run exactly (gh#1849)."""
    sim_full = short_sample_sim()
    forcing = sim_full.forcing.df.iloc[:300]
    sim_full.update_forcing(forcing)
    output_full = _run_loaded(sim_full, chunk_day=3660, n_jobs=1)

    sim_chunked = short_sample_sim()
    sim_chunked.update_forcing(forcing)
    output_chunked = _run_loaded(sim_chunked, chunk_day=1, n_jobs=1)

    assert TIMER_SENSITIVE_OUTPUTS.issubset(output_chunked.df.columns)
    pd.testing.assert_frame_equal(
        output_chunked.df,
        output_full.df,
        check_exact=True,
    )


def test_from_checkpoint_requires_config():
    """A checkpoint alone is not enough to continue a run."""
    checkpoint = SUEWSCheckpoint.from_grid_states({
        1: {"schema_version": 1, "members": {}}
    })

    with pytest.raises(ValueError, match="requires a YAML/SUEWSConfig"):
        SUEWSSimulation.from_checkpoint(None, checkpoint)

    with pytest.raises(RuntimeError, match="requires a loaded configuration"):
        SUEWSSimulation().continue_from(checkpoint)


def test_checkpoint_grid_ids_must_match_config(short_sample_sim):
    """Checkpoint continuation rejects missing and unexpected grid states."""
    sim = short_sample_sim()
    forcing = sim.forcing.df.iloc[:12]
    sim.update_forcing(forcing)
    checkpoint = SUEWSCheckpoint.from_grid_states(
        {2: _checkpoint_payload()},
        last_timestamp=forcing.index[0] - pd.Timedelta(seconds=300),
    )
    sim.continue_from(checkpoint)

    with pytest.raises(ValueError, match=r"missing checkpoint states.*unexpected"):
        _run_loaded(sim)


def test_legacy_checkpoint_requires_timer_metadata(short_sample_sim):
    """Version-1 state-only checkpoints fail with an actionable migration error."""
    sim = short_sample_sim()
    checkpoint = SUEWSCheckpoint.from_grid_states({
        1: {"schema_version": 1, "members": {}}
    })

    with pytest.raises(ValueError, match="has no elapsed timer metadata"):
        sim.continue_from(checkpoint)


def test_legacy_v2_checkpoint_rejected_for_dailystate_window_change(short_sample_sim):
    """Version-2 checkpoints from the legacy DailyState window are rejected cleanly."""
    sim = short_sample_sim()
    payload = _checkpoint_payload()
    payload["checkpoint_schema_version"] = 2
    checkpoint = SUEWSCheckpoint.from_grid_states({1: payload})

    with pytest.raises(ValueError, match=r"schema version 2.*DailyState.*version 5"):
        sim.continue_from(checkpoint)


def test_legacy_v3_checkpoint_rejected_for_timer_layout_change(short_sample_sim):
    """Version-3 checkpoints with legacy DyOHM timer latch fields are rejected cleanly."""
    sim = short_sample_sim()
    payload = _checkpoint_payload()
    payload["checkpoint_schema_version"] = 3
    checkpoint = SUEWSCheckpoint.from_grid_states({1: payload})

    with pytest.raises(ValueError, match=r"schema version 3.*gh#2333.*version 5"):
        sim.continue_from(checkpoint)


def test_legacy_v4_checkpoint_rejected_for_retired_anohm_buffers(short_sample_sim):
    """Version-4 checkpoints carrying the retired AnOHM buffers are rejected cleanly (gh#2907)."""
    sim = short_sample_sim()
    payload = _checkpoint_payload()
    payload["checkpoint_schema_version"] = 4
    checkpoint = SUEWSCheckpoint.from_grid_states({1: payload})

    with pytest.raises(ValueError, match=r"schema version 4.*AnOHM.*gh#2907.*version 5"):
        sim.continue_from(checkpoint)


def test_checkpoint_timestep_must_match_config(short_sample_sim):
    """Continuation rejects timer metadata from a different model timestep."""
    sim_first = short_sample_sim()
    forcing = sim_first.forcing.df.iloc[:24]
    sim_first.update_forcing(forcing.iloc[:12])
    _run_loaded(sim_first)

    grid_states = {
        grid_id: json.loads(state_json)
        for grid_id, state_json in sim_first.checkpoint.grid_states.items()
    }
    first_grid_id = next(iter(grid_states))
    grid_states[first_grid_id]["timer"]["tstep"] = 600
    checkpoint = SUEWSCheckpoint.from_grid_states(
        grid_states,
        last_timestamp=sim_first.checkpoint.last_timestamp,
    )
    sim_second = SUEWSSimulation.from_checkpoint(sim_first.config, checkpoint)
    sim_second.update_forcing(forcing.iloc[12:])

    with pytest.raises(RuntimeError, match="does not match configuration timestep"):
        _run_loaded(sim_second)


def test_checkpoint_file_continuation_roundtrip(
    short_sample_sim, short_sample_yaml_path, tmp_path
):
    """Checkpoint JSON files can be read back into continuation runs."""
    sim1 = short_sample_sim()
    forcing = sim1.forcing.df.iloc[:24]
    sim1.update_forcing(forcing.iloc[:12])
    _run_loaded(sim1)

    checkpoint_path = sim1.checkpoint.to_file(tmp_path / "Kc_SUEWS_checkpoint.json")
    sim2 = SUEWSSimulation.from_checkpoint(short_sample_yaml_path, checkpoint_path)
    sim2.update_forcing(forcing.iloc[12:24])
    output = _run_loaded(sim2)

    assert output.checkpoint is not None
    assert not output.df.empty
    assert Path(checkpoint_path).exists()


def _first_hour_checkpoint(short_sample_sim):
    """Run the first 12 short-sample rows and return (sim, checkpoint, 48 rows)."""
    sim = short_sample_sim()
    forcing = sim.forcing.df.iloc[:48]
    sim.update_forcing(forcing.iloc[:12])
    _run_loaded(sim, n_jobs=1)
    return sim, sim.checkpoint, forcing


def test_continuation_rejects_overlapping_forcing(short_sample_sim):
    """Forcing that restarts inside the checkpointed period is refused."""
    sim, checkpoint, forcing = _first_hour_checkpoint(short_sample_sim)
    sim_next = SUEWSSimulation.from_checkpoint(sim.config, checkpoint)
    sim_next.update_forcing(forcing.iloc[:12])

    with pytest.raises(
        ValueError, match=r"overlaps the checkpointed period.*reset\(\)"
    ):
        _run_loaded(sim_next, n_jobs=1)


def test_continuation_rejects_gapped_forcing(short_sample_sim):
    """Forcing that skips timesteps after the checkpoint is refused."""
    sim, checkpoint, forcing = _first_hour_checkpoint(short_sample_sim)
    sim_next = SUEWSSimulation.from_checkpoint(sim.config, checkpoint)
    sim_next.update_forcing(forcing.iloc[24:36])

    with pytest.raises(ValueError, match="leaving a gap after the checkpointed period"):
        _run_loaded(sim_next, n_jobs=1)


def test_continuation_check_ignores_validate_forcing_switch(short_sample_sim):
    """The continuity check is not part of the optional forcing validation."""
    sim, checkpoint, forcing = _first_hour_checkpoint(short_sample_sim)
    sim_next = SUEWSSimulation.from_checkpoint(sim.config, checkpoint)
    sim_next.update_forcing(forcing.iloc[24:36])

    with pytest.raises(ValueError, match="leaving a gap"):
        _run_loaded(sim_next, n_jobs=1, _validate_forcing=False)


def test_continuation_requires_last_timestamp_metadata(short_sample_sim):
    """A checkpoint without last_timestamp cannot be checked and is refused."""
    sim, checkpoint, forcing = _first_hour_checkpoint(short_sample_sim)
    bare = SUEWSCheckpoint.from_grid_states(checkpoint.grid_states)
    assert bare.last_timestamp is None
    sim_next = SUEWSSimulation.from_checkpoint(sim.config, bare)
    sim_next.update_forcing(forcing.iloc[12:24])

    with pytest.raises(ValueError, match="no last_timestamp metadata"):
        _run_loaded(sim_next, n_jobs=1)


def test_continuation_opt_out_allows_recycled_forcing(short_sample_sim):
    """check_continuity=False permits deliberate re-runs from the checkpoint."""
    sim, checkpoint, forcing = _first_hour_checkpoint(short_sample_sim)
    sim_next = SUEWSSimulation.from_checkpoint(
        sim.config, checkpoint, check_continuity=False
    )
    sim_next.update_forcing(forcing.iloc[:12])
    output = _run_loaded(sim_next, n_jobs=1)

    assert len(output.df) == 12
    # The opt-out applies to one run only: the new checkpoint is checked again.
    with pytest.raises(ValueError, match="overlaps the checkpointed period"):
        _run_loaded(sim_next, n_jobs=1)


def test_same_instance_repeated_run_is_rejected(short_sample_sim):
    """run() twice on one instance is an overlapping continuation."""
    sim = short_sample_sim()
    sim.update_forcing(sim.forcing.df.iloc[:12])
    _run_loaded(sim, n_jobs=1)

    with pytest.raises(ValueError, match=r"overlaps.*reset\(\)"):
        _run_loaded(sim, n_jobs=1)

    assert _run_loaded(sim.reset(), n_jobs=1).df.shape[0] == 12


def test_same_instance_date_sliced_continuation_is_accepted(short_sample_sim):
    """Contiguous start_date/end_date slices continue on one instance."""
    sim = short_sample_sim()
    forcing = sim.forcing.df.iloc[:24]
    sim.update_forcing(forcing)
    sim.run(end_date=forcing.index[11], n_jobs=1)
    output = sim.run(start_date=forcing.index[12], end_date=forcing.index[-1], n_jobs=1)

    assert output.df.index.get_level_values("datetime")[0] == forcing.index[12]
    assert len(output.df) == 12


def test_chunked_continuation_from_checkpoint_matches_uninterrupted_run(
    short_sample_sim,
):
    """A contiguous from_checkpoint run with internal chunking is not refused."""
    sim_full = short_sample_sim()
    forcing = sim_full.forcing.df.iloc[:600]
    sim_full.update_forcing(forcing)
    output_full = _run_loaded(sim_full, n_jobs=1)

    sim_first = short_sample_sim()
    sim_first.update_forcing(forcing.iloc[:12])
    _run_loaded(sim_first, n_jobs=1)

    sim_second = SUEWSSimulation.from_checkpoint(sim_first.config, sim_first.checkpoint)
    sim_second.update_forcing(forcing.iloc[12:])
    output_second = _run_loaded(sim_second, chunk_day=1, n_jobs=1)

    pd.testing.assert_frame_equal(
        output_second.df,
        output_full.df.loc[output_second.df.index],
        check_exact=True,
    )
