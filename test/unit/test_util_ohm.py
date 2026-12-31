"""Test OHM (Objective Hysteresis Model) calculation utilities."""

import numpy as np
import pandas as pd
import pytest

from supy.util._ohm import derive_ohm_coef, sim_ohm

pytestmark = [pytest.mark.unit, pytest.mark.contract("C-RESPONSE")]


@pytest.fixture(scope="module")
def fitted_diurnal_data():
    """Deterministic diurnal data and its shared OHM fit."""
    rng = np.random.default_rng(seed=2026)
    n_days = 7
    n_hours = n_days * 24
    idx = pd.date_range("2023-07-01", periods=n_hours, freq="h")
    hours = np.arange(n_hours) % 24

    qn = pd.Series(
        400 * np.maximum(0, np.sin(np.pi * (hours - 6) / 12))
        + rng.normal(0, 10, n_hours),
        index=idx,
    )
    qs = pd.Series(
        150 * np.maximum(0, np.sin(np.pi * (hours - 4) / 12))
        + rng.normal(0, 5, n_hours),
        index=idx,
    )
    return qn, qs, derive_ohm_coef(qs, qn)


class TestOHMCalculations:
    """Test OHM coefficient derivation and heat storage calculations."""

    def test_coefficient_derivation(self, fitted_diurnal_data):
        """Test OHM coefficient derivation gives physically reasonable values."""
        _, _, (a1, a2, a3) = fitted_diurnal_data

        # a1: QN coefficient (typically 0.1-0.5 for urban surfaces)
        assert 0 < a1 < 1.0, f"a1={a1:.3f} outside expected range"
        # a2: dQN/dt coefficient
        assert abs(a2) < 5.0, f"a2={a2:.3f} unreasonably large"
        # a3: intercept
        assert abs(a3) < 50, f"a3={a3:.3f} unreasonably large"

    def test_model_fit_quality(self, fitted_diurnal_data):
        """Test that OHM model fits observations reasonably well."""
        qn, qs, (a1, a2, a3) = fitted_diurnal_data
        qs_calc = sim_ohm(qn, a1, a2, a3)

        # Calculate R²
        valid = ~(qs_calc.isna() | qs.isna())
        ss_tot = ((qs[valid] - qs[valid].mean()) ** 2).sum()
        ss_res = ((qs[valid] - qs_calc[valid]) ** 2).sum()
        r2 = 1 - (ss_res / ss_tot)

        assert r2 > 0.5, f"R²={r2:.3f} indicates poor model fit"

    def test_surface_type_differences(self):
        """Test that urban surfaces have higher storage than grass."""
        hours = np.arange(24)
        idx = pd.date_range("2023-07-01", periods=24, freq="h")
        qn = pd.Series(400 * np.maximum(0, np.sin(np.pi * (hours - 6) / 12)), index=idx)

        # Urban: high storage, large phase lag
        qs_urban = pd.Series(
            200 * np.maximum(0, np.sin(np.pi * (hours - 3) / 12)), index=idx
        )
        # Grass: low storage, small phase lag
        qs_grass = pd.Series(
            50 * np.maximum(0, np.sin(np.pi * (hours - 5.5) / 12)), index=idx
        )

        a1_urban, _, _ = derive_ohm_coef(qs_urban, qn)
        a1_grass, _, _ = derive_ohm_coef(qs_grass, qn)

        assert a1_urban > a1_grass, "Urban should have higher a1 than grass"

    def test_energy_balance_closure(self):
        """Test that OHM-derived storage closes energy balance."""
        hours = np.arange(24)
        idx = pd.date_range("2023-07-01", periods=24, freq="h")

        # Create balanced energy budget
        qn = pd.Series(500 * np.maximum(0, np.sin(np.pi * (hours - 6) / 12)), index=idx)
        qh = pd.Series(200 * np.maximum(0, np.sin(np.pi * (hours - 7) / 12)), index=idx)
        qe = pd.Series(150 * np.maximum(0, np.sin(np.pi * (hours - 8) / 12)), index=idx)
        qs = qn - qh - qe  # Storage by residual

        a1, _, _ = derive_ohm_coef(qs, qn)

        # Peak storage should be positive (storing heat)
        assert qs[qn.idxmax()] > 0, "Peak storage should be positive"
        # a1 should be positive
        assert a1 > 0, "a1 should be positive for energy balance"

    def test_missing_data_handling(self, fitted_diurnal_data):
        """Test OHM handles missing data gracefully."""
        qn, qs, _ = fitted_diurnal_data

        # Introduce gaps
        qn_gaps = qn.copy()
        qs_gaps = qs.copy()
        gap_mask = np.random.default_rng(seed=2026).random(len(qn)) < 0.1
        qn_gaps[gap_mask] = np.nan
        qs_gaps[gap_mask] = np.nan

        a1, a2, a3 = derive_ohm_coef(qs_gaps, qn_gaps)

        assert not np.isnan(a1), "a1 should not be NaN with missing data"
        assert not np.isnan(a2), "a2 should not be NaN with missing data"
        assert not np.isnan(a3), "a3 should not be NaN with missing data"

    def test_fit_equals_least_squares_with_an_intercept(self):
        """Noisy data have no exact answer, so solve the normal problem directly."""
        rng = np.random.default_rng(seed=2026)
        idx = pd.date_range("2023-07-01", periods=200, freq="h")
        qn = pd.Series(rng.normal(150, 200, 200), index=idx)
        qs = 0.4 * qn - 30 + pd.Series(rng.normal(0, 25, 200), index=idx)
        rate = qn.diff()
        design = np.column_stack([qn, rate.fillna(rate.mean()), np.ones(200)])
        expected = np.linalg.lstsq(design, qs, rcond=None)[0]
        np.testing.assert_allclose(derive_ohm_coef(qs, qn), expected, rtol=1e-9)

    @pytest.mark.parametrize("dtype", ["float64", "Float64"])
    def test_an_evenly_rising_radiation_gives_no_rate_term(self, dtype):
        """Its change rate is constant but for rounding, which must not be fitted."""
        idx = pd.date_range("2023-07-01", periods=13, freq="h")
        qn = pd.Series(100 + 0.1 * np.arange(13), index=idx, dtype=dtype)
        qs = 0.4 * qn - 20 + np.resize([1, -1, 2], 13)
        slope, intercept = np.polyfit(qn.to_numpy(float), qs.to_numpy(float), 1)
        a1, a2, a3 = derive_ohm_coef(qs, qn)
        np.testing.assert_allclose([a1, a2, a3], [slope, 0, intercept], atol=1e-3)

    def test_nothing_to_fit_is_refused(self):
        """A series of gaps has no coefficients."""
        idx = pd.date_range("2023-07-01", periods=5, freq="h")
        gaps = pd.Series(np.nan, index=idx)
        with pytest.raises(ValueError, match="nothing to fit"):
            derive_ohm_coef(gaps, gaps)
