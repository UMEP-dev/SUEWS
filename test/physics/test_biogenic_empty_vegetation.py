"""An absent vegetation type contributes no biogenic carbon flux (#2101)."""

from copy import deepcopy
from functools import cache

import numpy as np
import pandas as pd
import pytest

from supy import SUEWSSimulation
from supy.data_model.core.physics_written import respell_options
from supy.data_model.core.site import LAIParams

pytestmark = [pytest.mark.physics, pytest.mark.contract("C-RESPONSE")]


@pytest.fixture(scope="module")
def co2_run(sample_config_loaded, sample_data_loaded):
    """Public dict path, supplied coefficients, and one complete summer day."""
    base = sample_config_loaded.model_dump(mode="json")
    respell_options(base)
    forcing = (
        sample_data_loaded[1].loc["2012-06-15 00:05:00":"2012-06-16 00:00:00"].copy()
    )
    assert len(forcing) == 288

    @cache
    def run(
        endpoint,
        grass_fraction=0.0,
        theta=0.96,
        method=32,
        zero_lai=None,
        evergreen_coefficients="as sample",
        evergreen_enhanced_beta=None,
    ):
        config = deepcopy(base)
        config["model"]["physics"]["emissions"] = {"value": method}
        respell_options(config)
        config["model"]["control"]["start_time"] = "2012-06-15"
        config["model"]["control"]["end_time"] = "2012-06-15"
        land = config["sites"][0]["properties"]["land_cover"]
        for surface in ("paved", "bldgs", "evetr", "dectr", "grass", "bsoil", "water"):
            land[surface]["sfr"] = {"value": 0.0}
        land[endpoint]["sfr"] = {"value": 1.0 - grass_fraction}
        land["grass"]["sfr"] = {"value": grass_fraction}
        land["grass"]["theta_bio_co2"] = {"value": theta}
        if zero_lai is not None:
            for name in ("lai_min", "lai_max"):
                land[zero_lai]["lai"][name] = {"value": 0.0}
        if evergreen_coefficients != "as sample":
            for name in ("alpha_bio_co2", "beta_bio_co2", "theta_bio_co2"):
                land["evetr"][name] = {"value": evergreen_coefficients}
        if evergreen_enhanced_beta is not None:
            land["evetr"]["beta_enh_bioco2"] = {"value": evergreen_enhanced_beta}
        simulation = SUEWSSimulation()
        simulation.update_config(config, auto_load_forcing=False)
        simulation.update_forcing(forcing)
        output = simulation.run(n_jobs=1).df
        pd.testing.assert_index_equal(
            output.index.get_level_values("datetime"),
            forcing.index,
            check_names=False,
        )
        return output

    return run


def carbon_fluxes(output):
    """Each timestep has complete carbon fluxes and closes independently."""
    names = ["Fc", "FcPhoto", "FcRespi", "FcMetab", "FcTraff", "FcBuild", "FcPoint"]
    fluxes = output["SUEWS"][names]
    values = fluxes.to_numpy()
    assert np.isfinite(values).all()
    assert not np.equal(values, -999.0).any()
    anthropogenic = fluxes[["FcMetab", "FcTraff", "FcBuild", "FcPoint"]].sum(
        axis=1, skipna=False
    )
    assert anthropogenic.ne(0).any()
    np.testing.assert_allclose(
        fluxes["Fc"],
        anthropogenic + fluxes["FcPhoto"] + fluxes["FcRespi"],
        rtol=0,
        atol=1e-12,
    )
    return fluxes


@pytest.mark.parametrize("endpoint", ["paved", "bsoil"])
@pytest.mark.parametrize("theta", [0.96, 0.83], ids=["equal", "unequal"])
def test_general_co2_empty_vegetation(endpoint, theta, co2_run):
    fluxes = carbon_fluxes(co2_run(endpoint, theta=theta))
    np.testing.assert_array_equal(fluxes[["FcPhoto", "FcRespi"]].to_numpy(), 0.0)


@pytest.mark.parametrize("endpoint", ["paved", "bsoil"])
def test_general_co2_dormant_coefficients_do_not_change_output(endpoint, co2_run):
    # All output groups, columns, rows and missing-value masks must agree.
    # The endpoint's existing non-CO2 missing diagnostics are not a finite oracle.
    pd.testing.assert_frame_equal(
        co2_run(endpoint, theta=0.96),
        co2_run(endpoint, theta=0.83),
        check_exact=True,
    )


@pytest.mark.parametrize("fraction", [0.05, 1e-6, 1e-12, 1e-20])
def test_general_co2_positive_vegetation_is_not_thresholded(fraction, co2_run):
    fluxes = carbon_fluxes(co2_run("paved", grass_fraction=fraction, theta=0.83))
    assert fluxes["FcPhoto"].ne(0).any()


@pytest.mark.parametrize("method", [12, 22, 32, 42])
@pytest.mark.parametrize("theta", [0.96, 0.83], ids=["equal", "unequal"])
def test_empty_vegetation_with_zero_grass_lai(method, theta, co2_run):
    fluxes = carbon_fluxes(
        co2_run("paved", method=method, theta=theta, zero_lai="grass")
    )
    np.testing.assert_array_equal(fluxes[["FcPhoto", "FcRespi"]].to_numpy(), 0.0)


@pytest.mark.parametrize("method", [12, 22, 32, 42])
@pytest.mark.parametrize("endpoint,fraction", [("paved", 0.3), ("bsoil", 1e-6)])
def test_absent_evergreen_lai_preserves_active_grass(
    endpoint, fraction, method, co2_run
):
    reference = carbon_fluxes(co2_run(endpoint, fraction, method=method))
    dormant = carbon_fluxes(
        co2_run(endpoint, fraction, method=method, zero_lai="evetr")
    )
    # Method 42 also uses grid-scale conductance, which can respond to LAI.
    # Local and general uptake depend directly on the grass that is present.
    if method != 42:
        pd.testing.assert_series_equal(
            dormant["FcPhoto"], reference["FcPhoto"], check_exact=True
        )
    assert dormant["FcPhoto"].ne(0).any() and reference["FcPhoto"].ne(0).any()
    if fraction > 0.01:
        assert dormant["FcRespi"].gt(0).any()


@pytest.mark.parametrize("given", [0.0, None], ids=["zero", "left out"])
@pytest.mark.parametrize("method", [12, 22])
def test_absent_evergreen_local_coefficients_do_not_affect_grass(
    method, given, co2_run
):
    reference = carbon_fluxes(co2_run("paved", 0.3, method=method))
    dormant = carbon_fluxes(
        co2_run("paved", 0.3, method=method, evergreen_coefficients=given)
    )
    pd.testing.assert_frame_equal(dormant, reference, check_exact=True)


def test_absent_evergreen_coefficients_can_be_left_out(co2_run):
    """The general method takes them as the -999 of a table file.

    It then uses the enhanced pair of the plants that are present. The pairs
    differ here, so that a number in place of the -999 would show.
    """

    def uptake(method, given):
        return co2_run(
            "paved",
            0.3,
            method=method,
            evergreen_coefficients=given,
            evergreen_enhanced_beta=20.0,
        )

    for method, same_as in ((32, -999.0), (42, "as sample")):
        left_out = uptake(method, None)
        assert carbon_fluxes(left_out)["FcPhoto"].ne(0).any()
        pd.testing.assert_frame_equal(left_out, uptake(method, same_as), check_exact=True)
    with_values = carbon_fluxes(uptake(32, "as sample"))
    assert with_values["FcPhoto"].ne(carbon_fluxes(uptake(32, None))["FcPhoto"]).any()


@pytest.fixture(scope="module")
def two_type_run(sample_config_loaded, sample_data_loaded):
    """Public path: 70 % paved, 30 % of one vegetation type, by default one summer day."""
    base = sample_config_loaded.model_dump(mode="json")
    respell_options(base)

    def run(
        present,
        absent,
        zero_absent_lai=False,
        changes=None,
        days=("2012-06-15", "2012-06-15"),
    ):
        first, last = map(pd.Timestamp, days)
        forcing = (
            sample_data_loaded[1]
            .loc[first + pd.Timedelta("5min") : last + pd.Timedelta("1D")]
            .copy()
        )
        config = deepcopy(base)
        config["model"]["control"]["start_time"] = days[0]
        config["model"]["control"]["end_time"] = days[1]
        land = config["sites"][0]["properties"]["land_cover"]
        for surface in ("paved", "bldgs", "evetr", "dectr", "grass", "bsoil", "water"):
            land[surface]["sfr"] = {"value": 0.0}
        land["paved"]["sfr"] = {"value": 0.7}
        land[present]["sfr"] = {"value": 0.3}
        if zero_absent_lai:
            for name in ("lai_min", "lai_max"):
                land[absent]["lai"][name] = {"value": 0.0}
        for (surface, field), value in (changes or {}).items():
            land[surface][field] = value
        simulation = SUEWSSimulation()
        simulation.update_config(config, auto_load_forcing=False)
        simulation.update_forcing(forcing)
        return simulation.run(n_jobs=1).df["SUEWS"]

    return run


# An absent deciduous type is not covered here: with lai_min = lai_max = 0 the
# daily phenology update divides by LAImax - LAIMin and drives the deciduous
# storage capacity to -Inf, a separate defect from the conductance term.
@pytest.mark.core
@pytest.mark.parametrize("present,absent", [("grass", "evetr"), ("dectr", "grass")])
def test_absent_vegetation_lai_does_not_change_surface_conductance(
    present, absent, two_type_run
):
    """An absent vegetation type with lai_max = 0 leaves every output unchanged (#2234).

    The leaf-area term of the surface conductance evaluated 0*LAI/0 for the
    absent type: release builds hid the NaN behind MAX(gsc_min, NaN) and pinned
    the conductance to its minimum, while checked builds stopped in cal_Stab.
    """
    reference = two_type_run(present, absent, zero_absent_lai=False)
    dormant = two_type_run(present, absent, zero_absent_lai=True)
    assert reference["QE"].notna().all() and reference["QE"].gt(0).any()
    pd.testing.assert_frame_equal(dormant, reference, check_exact=True)


@pytest.mark.core
def test_a_land_cover_without_area_changes_no_result(two_type_run):
    """Values that such a land cover leaves out, or gives out of order (gh#3274).

    Only what is written for the absent land covers themselves may differ. The
    days are in late spring, when the leaf area of the trees that are present
    grows.
    """
    changes = {("bsoil", "ohm_coef"): None, ("water", "ohm_coef"): None}
    for surface in ("dectr", "grass"):
        changes |= {
            (surface, "lai"): LAIParams().model_dump(mode="json"),
            (surface, "ohm_coef"): None,
            (surface, "ohm_threshold_summer_winter"): None,
            (surface, "ohm_threshold_wet_dry"): None,
            (surface, "alb_min"): {"value": 0.5},
            (surface, "alb_max"): {"value": 0.2},
        }
    days = ("2012-05-20", "2012-05-31")
    reference = two_type_run("evetr", "dectr", days=days)
    assert reference["QE"].notna().all() and reference["QE"].gt(0).any()
    assert reference["LAI"].nunique() > 1
    result = two_type_run("evetr", "dectr", days=days, changes=changes)
    own = [name for name in reference if name.endswith(("_DecTr", "_Grass"))]
    pd.testing.assert_frame_equal(
        result.drop(columns=own), reference.drop(columns=own), check_exact=True
    )


@pytest.mark.core
def test_a_site_without_vegetation_needs_no_conductance_values(
    sample_config_loaded, sample_data_loaded
):
    """Only the debug output of the response functions depends on them (gh#3276).

    The carbon uptake of plants follows the same functions here, and a second
    run starts from the state that the first one leaves behind.
    """
    given = sample_config_loaded.model_dump(mode="json")
    respell_options(given)
    given["model"]["physics"]["emissions"] = {
        "heat": "J11",
        "co2": {"anthropogenic": "detailed", "biogenic": "conductance"},
    }
    given["model"]["control"].update(start_time="2012-06-15", end_time="2012-06-15")
    properties = given["sites"][0]["properties"]
    for surface in ("evetr", "dectr", "grass"):
        properties["land_cover"][surface]["sfr"] = {"value": 0.0}
    properties["land_cover"]["paved"]["sfr"] = {"value": 0.48}
    without = deepcopy(given)
    del without["sites"][0]["properties"]["conductance"]
    forcing = sample_data_loaded[1].loc["2012-06-15 00:05:00":"2012-06-16 00:00:00"]

    def two_runs(config):
        first = SUEWSSimulation()
        first.update_config(config, auto_load_forcing=False)
        first.update_forcing(forcing.copy())
        output = first.run(n_jobs=1)
        second = SUEWSSimulation.from_state(output.state_final)
        second.update_forcing(forcing.copy())
        return [
            result.df.drop(columns="debug", level=0)
            for result in (output, second.run(n_jobs=1))
        ]

    for result, expected in zip(two_runs(without), two_runs(given), strict=True):
        assert expected["SUEWS"][["QE", "Fc", "FcPhoto"]].notna().all(axis=None)
        pd.testing.assert_frame_equal(result, expected, check_exact=True)
