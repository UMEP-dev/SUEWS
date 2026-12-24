"""Model-level checks of the implicit EHC surface coupling.

`ehc_surface_coupling: implicit` solves each facet's surface temperature together
with its conduction layers (backward Euler, linearised surface energy balance
as the top boundary) instead of iterating a relaxed fixed point on the residual
sensible heat flux. These tests run the short sample with storage_heat 5 and
check what that buys: the iteration ends at the minimum almost always, each
facet's residual sensible heat agrees with the aerodynamic flux implied by its
surface temperature, and a run split by a checkpoint or into chunks
reproduces the continuous run exactly.
"""

from functools import cache

import numpy as np
import pandas as pd
import pytest

from supy.data_model import SUEWSConfig
from supy.suews_sim import SUEWSSimulation
from supy.data_model.core.physics_written import respell_options

pytestmark = [
    pytest.mark.physics,
    pytest.mark.rust,
    pytest.mark.contract(
        "C-BALANCE",
        "C-RESPONSE",
        "C-RESTART",
        "C-EHC-RESTART",
        "C-VALID",
        "C-NATIVE-ERROR",
    ),
]

TIMESTEPS_PER_DAY = 288


def _ehc_sim(short_sample_sim, net_radiation, n_steps, coupling="implicit"):
    sim = short_sample_sim()
    cfg = sim.config.model_dump(exclude_none=True, mode="json")
    respell_options(cfg)
    cfg["model"]["physics"]["net_radiation"] = {"value": net_radiation}
    cfg["model"]["physics"]["storage_heat"] = {"value": "ehc"}
    cfg["model"]["physics"]["ehc_surface_coupling"] = {"value": coupling}
    respell_options(cfg)
    for key in ("_yaml_path", "_auto_generate_annotated", "_yaml_raw"):
        cfg.pop(key, None)
    sim.update_config(cfg, auto_load_forcing=False)
    sim.update_forcing(sim.forcing.df.iloc[:n_steps])
    return sim


def _run(sim, **kwargs):
    index = sim.forcing.index
    return sim.run(start_date=index[0], end_date=index[-1], n_jobs=1, **kwargs)


@pytest.fixture(scope="module")
def ehc_reference(short_sample_sim):
    """Read-only completed runs, cached by every setting that changes the run.

    Consumers must not mutate the simulation or output, or run it again.
    Variant and resumed simulations are always constructed separately.
    """

    @cache
    def completed(net_radiation, n_steps, coupling="implicit", chunk_day=3660):
        sim = _ehc_sim(short_sample_sim, net_radiation, n_steps, coupling=coupling)
        return sim, _run(sim, chunk_day=chunk_day)

    return completed


@pytest.fixture(scope="module")
def implicit_two_day_output(ehc_reference, net_radiation):
    out = ehc_reference(net_radiation, 2 * TIMESTEPS_PER_DAY)[1].df
    return out


@pytest.mark.parametrize(
    "net_radiation",
    [3, 1003],
    ids=["plan-area-slab", "spartacus-facets"],
    scope="module",
)
def test_implicit_coupling_converges_without_relaxation(
    implicit_two_day_output, net_radiation
):
    """Fresh implicit starts converge well inside the cap without relaxation."""
    out = implicit_two_day_output
    suews = out["SUEWS"]
    for name in ("QN", "QF", "QS", "QE", "QH"):
        assert np.isfinite(suews[name]).all(), name
    # grid ledger Q* + QF = QH + QE + QS (no snow in the sample) to round-off
    ledger = suews["QN"] + suews["QF"] - suews["QH"] - suews["QE"] - suews["QS"]
    assert np.abs(ledger.to_numpy()).max() < 1e-8
    # the debug counter is one past the last pass; the loop's floor is two
    # passes and its cap 59
    n_iter = out["debug", "iter"].to_numpy()
    capped = n_iter >= 60
    # The steady initial envelope and indoor film remove the six startup
    # caps seen with a cold profile and bare indoor boundary.
    # Keep this regression strict; the annual comparison covers the full trajectory.
    assert not capped.any()
    assert n_iter.max() < 15
    assert n_iter.mean() < 4.5


def test_implicit_facets_close_their_surface_energy_balance(short_sample_sim):
    """Residual QH of each roof and wall facet equals rho*cp*(Ts - Ta)/r_a."""
    sim = _ehc_sim(short_sample_sim, 1003, 2 * TIMESTEPS_PER_DAY)
    out = _run(sim).df
    ehc, dbg = out["EHC"], out["debug"]
    h = dbg["avdens"] * dbg["avcp"] / dbg["RA"]
    times = out.index.get_level_values("datetime")
    ta = sim.forcing.df["Tair"].reindex(times).to_numpy()
    assert np.isfinite(ta).all()
    for facet in ("Roof", "Wall"):
        for layer in (1, 2, 3):
            qh_residual = ehc[f"QH_{facet}_{layer}"].to_numpy()
            qh_aero = h.to_numpy() * (ehc[f"Ts_{facet}_{layer}"].to_numpy() - ta)
            mismatch = np.abs(qh_residual - qh_aero)
            # closes to the outer-loop tolerance (QE and r_a lag one pass)
            assert np.quantile(mismatch, 0.99) < 1.0, (
                facet,
                layer,
                np.quantile(mismatch, [0.5, 0.99, 1]),
            )


@pytest.fixture(scope="module")
def checkpoint_outputs(short_sample_sim, ehc_reference, net_radiation, split):
    sim_full, out_full = ehc_reference(net_radiation, 300)

    sim_first = _ehc_sim(short_sample_sim, net_radiation, max(2, split))
    sim_first.run(end_date=sim_first.forcing.index[split - 1], n_jobs=1)
    sim_second = SUEWSSimulation.from_checkpoint(sim_first.config, sim_first.checkpoint)
    sim_second.update_forcing(sim_full.forcing.df.iloc[split:])
    out_second = _run(sim_second)

    return (out_full, out_second)


@pytest.mark.parametrize("net_radiation", [3, 1003], scope="module")
@pytest.mark.parametrize("split", [1, TIMESTEPS_PER_DAY], scope="module")
def test_implicit_checkpoint_continuation_matches_continuous_run(
    checkpoint_outputs, net_radiation, split
):
    out_full, out_second = checkpoint_outputs

    pd.testing.assert_frame_equal(
        out_second.df[["SUEWS", "EHC"]],
        out_full.df[["SUEWS", "EHC"]].loc[out_second.df.index],
        check_exact=True,
    )


@pytest.fixture(scope="module")
def chunked_outputs(ehc_reference, net_radiation):
    out_full = ehc_reference(net_radiation, 300)[1]
    out_chunked = ehc_reference(net_radiation, 300, chunk_day=1)[1]
    return (out_full, out_chunked)


@pytest.mark.parametrize("net_radiation", [3, 1003], scope="module")
def test_implicit_chunked_run_matches_uninterrupted_run(chunked_outputs, net_radiation):
    out_full, out_chunked = chunked_outputs
    pd.testing.assert_frame_equal(
        out_chunked.df[["SUEWS", "EHC"]],
        out_full.df[["SUEWS", "EHC"]],
        check_exact=True,
    )


@pytest.fixture(scope="module")
def absent_layer_output(
    short_sample_sim, net_radiation, surface, label, property_name, absent_value
):
    sim = _ehc_sim(short_sample_sim, net_radiation, TIMESTEPS_PER_DAY)
    cfg = sim.config.model_dump(exclude_none=True, mode="json")
    respell_options(cfg)
    cfg["sites"][0]["properties"]["land_cover"][surface]["thermal_layers"][
        property_name
    ] = {"value": [absent_value] * 5}
    for key in ("_yaml_path", "_auto_generate_annotated", "_yaml_raw"):
        cfg.pop(key, None)
    sim.update_config(cfg, auto_load_forcing=False)
    out = _run(sim).df
    return out


@pytest.mark.parametrize(
    "net_radiation,surface,label",
    [
        (3, "bldgs", "Bldgs"),
        (3, "water", "Water"),
        (1003, "paved", "Paved"),
        (1003, "water", "Water"),
    ],
    scope="module",
)
@pytest.mark.parametrize(
    "property_name,absent_value", [("rho_cp", 0.0), ("dz", -999.0)], scope="module"
)
def test_implicit_surface_without_thermal_layers_still_converges(
    absent_layer_output, net_radiation, surface, label, property_name, absent_value
):
    """A wholly absent column stores nothing and must not stall either solver."""
    out = absent_layer_output
    assert np.equal(np.abs(out["EHC", f"QS_{label}"].to_numpy()).max(), 0.0)
    assert np.abs(out["SUEWS", "QS"].to_numpy()).max() > 1.0
    assert out["debug", "iter"].max() < 15


SURFACES = (
    ("paved", "Paved"),
    ("bldgs", "Bldgs"),
    ("evetr", "EveTr"),
    ("dectr", "DecTr"),
    ("grass", "Grass"),
    ("bsoil", "BSoil"),
    ("water", "Water"),
)


def _v(node):
    return node["value"] if isinstance(node, dict) and "value" in node else node


def _site(sim):
    return sim.config.model_dump(exclude_none=True, mode="json")["sites"][0]


def _update_site(sim, edit):
    cfg = sim.config.model_dump(exclude_none=True, mode="json")
    respell_options(cfg)
    edit(cfg)
    for key in ("_yaml_path", "_auto_generate_annotated", "_yaml_raw"):
        cfg.pop(key, None)
    sim.update_config(cfg, auto_load_forcing=False)


@pytest.fixture(scope="module")
def building_output(ehc_reference, net_radiation):
    sim, output = ehc_reference(net_radiation, TIMESTEPS_PER_DAY)
    out = output.df
    return (sim, out)


@pytest.mark.parametrize(
    "net_radiation",
    [3, 1003],
    ids=["plan-area-slab", "spartacus-facets"],
    scope="module",
)
def test_implicit_building_qf_enters_through_the_indoor_boundary(
    building_output, net_radiation
):
    """No facet carries QF: the envelope takes in what the indoor boundary
    conducts into it, and the rest of QF goes to the air (grid QH)."""
    sim, out = building_output
    suews, ehc = out["SUEWS"], out["EHC"]
    land_cover = _site(sim)["properties"]["land_cover"]

    np.testing.assert_allclose(
        ehc["QF_Air"], suews["QF"] - ehc["QIndoor_EHC"], rtol=0, atol=1e-9
    )
    # grid QS is the area-weighted surface QS; the building tile's includes
    # its indoor input, so the ledger Q* + QF = QH + QE + QS still closes
    qs_sum = sum(
        float(_v(land_cover[key]["sfr"])) * ehc[f"QS_{name}"] for key, name in SURFACES
    )
    np.testing.assert_allclose(suews["QS"], qs_sum, rtol=0, atol=1e-8)
    # buildings are heated (the indoor boundary is warmer than the envelope)
    assert ehc["QIndoor_EHC"].mean() > 0.0
    assert (ehc["QF_Bldg"] >= 0.0).all()
    assert (ehc["QF_Bldg"] <= suews["QF"] + 1e-9).all()
    if net_radiation < 1000:
        # backward Euler on one slab: dU/dt = q_top - q_bottom exactly
        dudt = suews["QS"] - ehc["QIndoor_EHC"] - ehc["QBot_EHC"]
        np.testing.assert_allclose(ehc["dUdt_EHC"], dudt, rtol=0, atol=1e-8)


@pytest.fixture(scope="module")
def zero_qf_output(short_sample_sim, net_radiation):
    sim = _ehc_sim(short_sample_sim, net_radiation, TIMESTEPS_PER_DAY)
    _update_site(
        sim, lambda cfg: cfg["model"]["physics"].update(emissions={"value": "observed"})
    )
    forcing = sim.forcing.df.copy()
    forcing["qf"] = 0.0
    sim.update_forcing(forcing)
    out = _run(sim).df
    return out


@pytest.mark.parametrize(
    "net_radiation", [3, 1003], ids=["slab", "facets"], scope="module"
)
def test_implicit_zero_qf_retains_indoor_input_and_closes_ledger(
    zero_qf_output, net_radiation
):
    """A zero emissions inventory does not cap the prescribed indoor input."""
    out = zero_qf_output
    suews, ehc = out["SUEWS"], out["EHC"]
    assert np.equal(suews["QF"], 0.0).all()
    np.testing.assert_allclose(ehc["QF_Air"], -ehc["QIndoor_EHC"], rtol=0, atol=1e-9)
    assert (ehc.loc[ehc["QIndoor_EHC"] > 0.0, "QF_Air"] < 0.0).all()
    assert (ehc["QIndoor_EHC"] > 0.0).any()
    ledger = suews["QN"] + suews["QF"] - suews["QH"] - suews["QE"] - suews["QS"]
    np.testing.assert_allclose(ledger, 0.0, rtol=0, atol=1e-8)


def test_observed_qf_uses_building_energy_fraction_as_fallback(short_sample_sim):
    """Observed QF has no split by source: QF_Bldg = QF0_BEU x QF."""
    sim = _ehc_sim(short_sample_sim, 3, TIMESTEPS_PER_DAY)
    _update_site(
        sim, lambda cfg: cfg["model"]["physics"].update(emissions={"value": "observed"})
    )
    forcing = sim.forcing.df.copy()
    forcing["qf"] = 30.0
    sim.update_forcing(forcing)
    out = _run(sim).df
    beu = _site(sim)["properties"]["anthropogenic_emissions"]["heat"]["qf0_beu"]
    fractions = {float(_v(beu["working_day"])), float(_v(beu["holiday"]))}
    ratio = (out["EHC", "QF_Bldg"] / out["SUEWS", "QF"]).round(12)
    assert set(ratio.unique()) <= fractions


def _depth_over_damping(layers, w_sec):
    dz, k, cp = (
        np.asarray(_v(layers[name]), dtype=float) for name in ("dz", "k", "rho_cp")
    )
    depth = dz.sum()
    kappa = depth**2 / ((dz / k).sum() * (cp * dz).sum())
    return depth / np.sqrt(2 * kappa / w_sec)


def _expected_deep_temperature(site, times):
    props = site["properties"]
    t_mean = float(_v(props["temperature_air_annual_mean"]))
    t_amp = 0.5 * float(_v(props["temperature_air_month_mean_diffmax"]))
    t0 = 15.0 + (0.5 * 365.25 if float(_v(props["lat"])) < 0 else 0.0)
    w_day = 2 * np.pi / 365.25
    w_sec = w_day / 86400.0
    dectime = (times.dayofyear - 1) + times.hour / 24 + times.minute / 1440
    total, weight = 0.0, 0.0
    for key, _ in SURFACES:
        lc = props["land_cover"][key]
        sfr = float(_v(lc["sfr"]))
        if key == "bldgs" or sfr <= 0:
            continue
        depth_ratio = _depth_over_damping(lc["thermal_layers"], w_sec)
        phase = w_day * (np.asarray(dectime) + 1.0 - t0)
        total += sfr * (
            t_mean - t_amp * np.exp(-depth_ratio) * np.cos(phase - depth_ratio)
        )
        weight += sfr
    return total / weight


def test_implicit_lower_boundaries_follow_annual_wave_and_indoor_setpoint(
    short_sample_sim,
):
    sim = _ehc_sim(short_sample_sim, 3, TIMESTEPS_PER_DAY)
    out = _run(sim).df
    times = out.index.get_level_values("datetime")
    site = _site(sim)
    # deep soil: annual mean plus the damped, lagged annual wave at each
    # column's depth (one 5-minute step of timing slack is ~1e-4 K)
    np.testing.assert_allclose(
        out["EHC", "T_Deep_EHC"], _expected_deep_temperature(site, times), atol=2e-3
    )
    # indoor: the configured setpoint (sample: 20 degC)
    setpoint = float(_v(site["properties"]["stebbs"]["temperature_air_indoor_initial"]))
    assert (out["EHC", "T_Indoor_EHC"] == setpoint).all()

    # a fresh simulation: a second run() of the first would continue from its end
    sim = _ehc_sim(short_sample_sim, 3, TIMESTEPS_PER_DAY)
    _update_site(
        sim,
        lambda cfg: cfg["sites"][0]["properties"]["stebbs"].update(
            temperature_air_indoor_initial={"value": 17.0}
        ),
    )
    out = _run(sim).df
    assert np.equal(out["EHC", "T_Indoor_EHC"], 17.0).all()


def test_explicit_coupling_keeps_its_configured_boundaries(short_sample_sim):
    """The new boundaries belong to the implicit coupling only."""
    sim = _ehc_sim(short_sample_sim, 3, TIMESTEPS_PER_DAY, coupling="explicit")
    out = _run(sim).df
    assert (
        np.equal(out["EHC", "T_Indoor_EHC"], -999.0).all()
        or out["EHC", "T_Indoor_EHC"].isna().all()
    )
    site = _site(sim)
    tin = {key: float(_v(site["initial_states"][key]["tin"])) for key, _ in SURFACES}
    sfr = {
        key: float(_v(site["properties"]["land_cover"][key]["sfr"]))
        for key, _ in SURFACES
    }
    ground = [key for key, _ in SURFACES if key != "bldgs" and sfr[key] > 0]
    expected = sum(sfr[k] * tin[k] for k in ground) / sum(sfr[k] for k in ground)
    np.testing.assert_allclose(out["EHC", "T_Deep_EHC"], expected, rtol=0, atol=1e-12)


def test_implicit_indoor_boundary_follows_stebbs(short_sample_sim):
    """With STEBBS running, the indoor boundary is its indoor air temperature."""
    sim = _ehc_sim(short_sample_sim, 3, TIMESTEPS_PER_DAY)
    _update_site(
        sim, lambda cfg: cfg["model"]["physics"]["stebbs"].update(enabled=True)
    )
    out = _run(sim).df
    t_indoor = out["EHC", "T_Indoor_EHC"]
    tair_ind = out["STEBBS", "Tair_ind"] - 273.15
    np.testing.assert_allclose(t_indoor, tair_ind, rtol=0, atol=1e-9)
    assert t_indoor.std() > 0.0


@pytest.fixture(scope="module")
def envelope_outputs(short_sample_sim, r_roof, r_wall):
    automatic = _ehc_sim(short_sample_sim, 1003, 6)
    manual = _ehc_sim(short_sample_sim, 1003, 6)
    tair = float(automatic.forcing.df["Tair"].iloc[0])

    def prepare(cfg, automatic_profile):
        physics = cfg["model"]["physics"]
        physics["control_ehc_initial_profile"] = automatic_profile
        physics["resistance_ehc_indoor_roof"] = r_roof
        physics["resistance_ehc_indoor_wall"] = r_wall
        if automatic_profile:
            return
        site = cfg["sites"][0]
        indoor = _v(site["properties"]["stebbs"]["temperature_air_indoor_initial"])
        for facets, rsi in (("roofs", r_roof), ("walls", r_wall)):
            for material, state in zip(
                site["properties"]["vertical_layers"][facets],
                site["initial_states"][facets],
            ):
                layers = material["thermal_layers"]
                resistance = np.array(_v(layers["dz"])) / np.array(_v(layers["k"]))
                centres = np.cumsum(resistance) - 0.5 * resistance
                state["temperature"] = {
                    "value": (
                        tair + (indoor - tair) * centres / (sum(resistance) + rsi)
                    ).tolist()
                }

    _update_site(automatic, lambda cfg: prepare(cfg, True))
    _update_site(manual, lambda cfg: prepare(cfg, False))
    return (_run(automatic).df[["SUEWS", "EHC"]], _run(manual).df[["SUEWS", "EHC"]])


@pytest.mark.parametrize(
    "r_roof,r_wall", [(0.10, 0.13), (0.0, 0.0), (0.25, 0.30)], scope="module"
)
def test_fresh_envelope_matches_manually_prepared_resistance_profile(
    envelope_outputs, r_roof, r_wall
):
    """Automatic preparation and an explicitly supplied steady profile agree."""
    automatic, manual = envelope_outputs
    pd.testing.assert_frame_equal(automatic, manual, atol=1e-9, rtol=1e-11)


@pytest.fixture(scope="module")
def explicit_option_outputs(short_sample_sim, net_radiation):
    baseline = _ehc_sim(short_sample_sim, net_radiation, 6, coupling="explicit")
    changed = _ehc_sim(short_sample_sim, net_radiation, 6, coupling="explicit")

    def edit(cfg):
        cfg["model"]["physics"].update(
            control_ehc_initial_profile=False,
            resistance_ehc_indoor_roof=0.5,
            resistance_ehc_indoor_wall=0.8,
        )

    _update_site(changed, edit)
    return (_run(baseline).df, _run(changed).df)


@pytest.mark.parametrize("net_radiation", [3, 1003], scope="module")
def test_explicit_coupling_ignores_indoor_options(
    explicit_option_outputs, net_radiation
):
    baseline, changed = explicit_option_outputs
    pd.testing.assert_frame_equal(baseline, changed, check_exact=True)


def test_legacy_saved_state_disables_configuration_initialisation(short_sample_sim):
    original = _ehc_sim(short_sample_sim, 1003, 2)
    with pytest.warns(DeprecationWarning, match="legacy DFState"):
        resumed = SUEWSSimulation.from_state(original.state_init)
    assert not resumed.state_init["control_ehc_initial_profile", "0"].any()
    # from_state owns a copy: the source configuration remains unchanged.
    assert original.state_init["control_ehc_initial_profile", "0"].all()


@pytest.fixture(scope="module")
def stability_outputs(short_sample_sim, ehc_reference, control, coupling):
    _, output = ehc_reference(3, TIMESTEPS_PER_DAY, coupling=coupling)
    changed = _ehc_sim(short_sample_sim, 3, TIMESTEPS_PER_DAY, coupling=coupling)
    _update_site(
        changed,
        lambda cfg: cfg["model"]["physics"].update(control_ehc_stability=control),
    )
    reference = output.df
    return (reference, _run(changed).df)


@pytest.mark.parametrize("control", ["off", "relax", "secant"], scope="module")
@pytest.mark.parametrize("coupling", ["explicit", "implicit"], scope="module")
def test_stability_controls_preserve_early_convergence(
    stability_outputs, control, coupling
):
    reference, actual = stability_outputs
    if coupling == "implicit":
        assert reference["debug", "iter"].max() <= 16
    pd.testing.assert_frame_equal(actual, reference, check_exact=True)
    assert np.array_equal(
        actual.to_numpy().view(np.uint64), reference.to_numpy().view(np.uint64)
    )


@pytest.mark.parametrize("control", ["relax", "secant"], scope="module")
def test_legacy_state_retains_stability_control(short_sample_sim, control):
    original = _ehc_sim(short_sample_sim, 3, 2)
    _update_site(
        original,
        lambda cfg: cfg["model"]["physics"].update(control_ehc_stability=control),
    )
    with pytest.warns(DeprecationWarning, match="legacy DFState"):
        resumed = SUEWSSimulation.from_state(original.state_init)
    np.testing.assert_array_equal(
        resumed.state_init["control_ehc_stability", "0"],
        original.state_init["control_ehc_stability", "0"],
    )


@pytest.fixture(scope="module")
def august_checkpoint_outputs(control):
    def simulation():
        sim = SUEWSSimulation.from_sample_data()
        _update_site(
            sim,
            lambda cfg: cfg["model"]["physics"].update(
                storage_heat="ehc",
                net_radiation={"narp": {"ldown": "air"}},
                ehc_surface_coupling="implicit",
                control_ehc_stability=control,
            ),
        )
        return sim

    end = pd.Timestamp("2012-08-18 05:00")
    split = pd.Timestamp("2012-08-18 04:45")
    continuous = simulation()
    expected = continuous.run(end_date=end, n_jobs=1).df
    first = simulation()
    first.run(end_date=split, n_jobs=1)
    resumed = SUEWSSimulation.from_checkpoint(first.config, first.checkpoint)
    forcing = continuous.forcing.df
    resumed.update_forcing(
        forcing.loc[(forcing.index > split) & (forcing.index <= end)]
    )
    actual = _run(resumed).df
    return (actual, expected)


@pytest.mark.core
@pytest.mark.slow(
    reason="Fixture runs January-to-August simulations; excluded from routine PR runs"
)
@pytest.mark.parametrize("control", ["relax", "secant"], scope="module")
def test_stability_control_checkpoint_after_august_cycle(
    august_checkpoint_outputs, control
):
    """Late-pass history is timestep-local and cannot leak across a checkpoint."""
    actual, expected = august_checkpoint_outputs
    pd.testing.assert_frame_equal(actual, expected.loc[actual.index], check_exact=True)


@pytest.fixture(scope="module")
def other_storage_outputs(short_sample_sim, storage_heat, include_qf):
    outputs = []
    for coupling in (None, "explicit"):
        sim = short_sample_sim()
        cfg = sim.config.model_dump(exclude_none=True, mode="json")
        respell_options(cfg)
        physics = cfg["model"]["physics"]
        physics["storage_heat"] = {"value": storage_heat}
        physics["ohm_inc_qf"] = {"value": int(include_qf)}
        physics.pop("ehc_surface_coupling", None)
        if coupling is not None:
            physics["ehc_surface_coupling"] = coupling
        if storage_heat == 7:
            physics["net_radiation"] = {"spartacus": {"ldown": "air"}}
            physics["stebbs"]["enabled"] = True
        for key in ("_yaml_path", "_auto_generate_annotated", "_yaml_raw"):
            cfg.pop(key, None)
        sim.update_config(SUEWSConfig.model_validate(cfg), auto_load_forcing=False)
        if storage_heat == 0:
            forcing = sim.forcing.df.copy()
            forcing["qs"] = 30.0
            sim.update_forcing(forcing)
        outputs.append(
            sim.run(end_date=sim.forcing.index[TIMESTEPS_PER_DAY - 1], n_jobs=1).df
        )
    return outputs


@pytest.mark.parametrize(
    "storage_heat,include_qf",
    [(0, False), (1, False), (1, True), (6, False), (6, True), (7, False), (8, False), (8, True)],
    scope="module",
)
def test_coupling_default_is_inert_for_other_storage_methods(
    other_storage_outputs, storage_heat, include_qf
):
    """Every runnable non-EHC storage scheme ignores the EHC selector exactly."""
    outputs = other_storage_outputs
    pd.testing.assert_frame_equal(*outputs, check_exact=True)
    np.testing.assert_array_equal(
        outputs[0].to_numpy().view(np.uint64), outputs[1].to_numpy().view(np.uint64)
    )


@pytest.fixture(scope="module")
def malformed_layer_error(
    short_sample_sim, net_radiation, surface, layer, property_name, invalid
):
    sim = _ehc_sim(short_sample_sim, net_radiation, 2)
    cfg = sim.config.model_dump(exclude_none=True, mode="json")
    respell_options(cfg)
    thermal = cfg["sites"][0]["properties"]["land_cover"][surface]["thermal_layers"]
    thermal[property_name]["value"][layer] = invalid
    for key in ("_yaml_path", "_auto_generate_annotated", "_yaml_raw"):
        cfg.pop(key, None)
    try:
        sim.update_config(cfg, auto_load_forcing=False)
        _run(sim)
    except (ValueError, RuntimeError) as error:
        return error
    return None


# Each case is costly (update_config through the public API, then a model run), so
# the five axes (net radiation scheme, surface, layer, property, invalid value)
# are covered pairwise rather than as their full 144-case product. The NaN rows
# are refused by the data model's finite-value check in update_config, before
# any run, so they show rejection at the API rather than in the kernel's layer
# guard. Pairwise means every value of every axis appears, and every pair of
# values from two axes appears in at least one case. A fault tied to one axis
# or to two axes together (a property checked only at some layers, NaN
# slipping past one property's check) still leaves a case that the public API
# accepts, so the case fails. Each case asserts rejection through the public
# API (update_config or the run), not which of the two rejects it. The test
# below checks the pairwise coverage against axis values written out there. The last two rows
# go beyond pairwise: they put each whole-column absence sentinel (dz = -999,
# rho_cp = 0) in the first layer, so a predicate that read only layer 1 would
# mistake a column with one bad layer for an absent one and skip the check.
_SLAB, _FACETS = 3, 1003
_FIRST, _INTERIOR, _BOTTOM = 0, 1, 4
_NAN = float("nan")
_MALFORMED_LAYER_CASES = [
    pytest.param(_SLAB, "paved", _INTERIOR, "dz", 0.0, id="slab-paved-interior-dz-zero"),
    pytest.param(_FACETS, "water", _FIRST, "dz", -1.0, id="facets-water-first-dz-neg1"),
    pytest.param(_SLAB, "water", _BOTTOM, "dz", -999.0, id="slab-water-bottom-dz-neg999"),
    pytest.param(_FACETS, "paved", _FIRST, "dz", _NAN, id="facets-paved-first-dz-nan"),
    pytest.param(_SLAB, "water", _FIRST, "k", 0.0, id="slab-water-first-k-zero"),
    pytest.param(_SLAB, "paved", _BOTTOM, "k", -1.0, id="slab-paved-bottom-k-neg1"),
    pytest.param(_FACETS, "paved", _INTERIOR, "k", -999.0, id="facets-paved-interior-k-neg999"),
    pytest.param(_SLAB, "water", _BOTTOM, "k", _NAN, id="slab-water-bottom-k-nan"),
    pytest.param(_FACETS, "paved", _BOTTOM, "rho_cp", 0.0, id="facets-paved-bottom-rho_cp-zero"),
    pytest.param(_FACETS, "water", _INTERIOR, "rho_cp", -1.0, id="facets-water-interior-rho_cp-neg1"),
    pytest.param(_SLAB, "water", _FIRST, "rho_cp", -999.0, id="slab-water-first-rho_cp-neg999"),
    pytest.param(_SLAB, "paved", _INTERIOR, "rho_cp", _NAN, id="slab-paved-interior-rho_cp-nan"),
    pytest.param(_FACETS, "water", _FIRST, "dz", -999.0, id="facets-water-first-dz-neg999"),
    pytest.param(_SLAB, "paved", _FIRST, "rho_cp", 0.0, id="slab-paved-first-rho_cp-zero"),
]


@pytest.mark.parametrize(
    "net_radiation,surface,layer,property_name,invalid",
    _MALFORMED_LAYER_CASES,
    scope="module",
)
def test_implicit_rejects_malformed_layers(
    malformed_layer_error, net_radiation, surface, layer, property_name, invalid
):
    """Malformed active columns fail visibly instead of dropping heat storage."""
    error = malformed_layer_error
    with pytest.raises((ValueError, RuntimeError), match="thermal layer"):
        if error is not None:
            raise error


def test_malformed_layer_cases_cover_every_pair_of_axis_values():
    """The reduced case list keeps every pair of values from any two axes.

    The expected values are written out here, not read from the cases, so a
    deleted row that was the only carrier of a pair fails this test.
    """
    expected = (
        {_SLAB, _FACETS},
        {"paved", "water"},
        {_FIRST, _INTERIOR, _BOTTOM},
        {"dz", "k", "rho_cp"},
        {0.0, -1.0, -999.0, "nan"},
    )

    def norm(value):
        return "nan" if isinstance(value, float) and np.isnan(value) else value

    rows = [tuple(norm(v) for v in case.values) for case in _MALFORMED_LAYER_CASES]
    assert len({case.id for case in _MALFORMED_LAYER_CASES}) == len(rows)
    for i in range(len(expected)):
        for j in range(i + 1, len(expected)):
            seen = {(row[i], row[j]) for row in rows}
            missing = {(a, b) for a in expected[i] for b in expected[j]} - seen
            assert not missing, (i, j, sorted(map(str, missing)))
    # The two rows beyond pairwise: each whole-column absence sentinel in the
    # first layer.
    assert (_FACETS, "water", _FIRST, "dz", -999.0) in rows
    assert (_SLAB, "paved", _FIRST, "rho_cp", 0.0) in rows


@pytest.fixture(scope="module")
def facet_layer_error(short_sample_sim, facet, layer):
    sim = _ehc_sim(short_sample_sim, 1003, 2)

    def edit(cfg):
        thermal = cfg["sites"][0]["properties"]["vertical_layers"][facet][0][
            "thermal_layers"
        ]
        thermal["dz"]["value"][layer] = 0.0

    _update_site(sim, edit)
    try:
        _run(sim)
    except (ValueError, RuntimeError) as error:
        return error
    return None


@pytest.mark.parametrize("facet", ["roofs", "walls"], scope="module")
@pytest.mark.parametrize(
    "layer", [0, 1, 4], ids=["first", "interior", "bottom"], scope="module"
)
def test_implicit_rejects_zero_thickness_in_building_facets(
    facet_layer_error, facet, layer
):
    error = facet_layer_error
    with pytest.raises((ValueError, RuntimeError), match="thermal layer"):
        if error is not None:
            raise error
