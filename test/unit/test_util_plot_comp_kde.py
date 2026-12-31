"""Regression tests for ``supy.util.plot_comp`` KDE overlay."""

from __future__ import annotations

import io
import warnings

import matplotlib

matplotlib.use("Agg")

from matplotlib.collections import PolyCollection
from matplotlib.contour import QuadContourSet
import matplotlib.pyplot as plt
import numpy as np
import pandas as pd
import pytest

from supy.util import plot_comp

pytestmark = [pytest.mark.unit, pytest.mark.contract("C-API", "C-OUTPUT")]


@pytest.fixture(autouse=True)
def _close_figures():
    """Close all matplotlib figures after each test to prevent resource leaks."""
    yield
    plt.close("all")


def _make_sample_comparison_df(col_x: str = "Obs", col_y: str = "Sim") -> pd.DataFrame:
    """Create a deterministic bivariate comparison DataFrame with one NaN row."""
    rng = np.random.default_rng(2026)
    n_samples = 200
    obs = rng.normal(100.0, 20.0, size=n_samples)
    sim = 0.95 * obs + 5.0 + rng.normal(0.0, 8.0, size=n_samples)
    df = pd.DataFrame({col_x: obs, col_y: sim})
    df.loc[n_samples] = [np.nan, 42.0]
    return df


def test_plot_comp_show_pdf_default_draws_filled_kde_contours():
    """plot_comp(..., show_pdf=True) renders filled KDE contours."""
    df_var = _make_sample_comparison_df()

    fig_base, ax_base = plot_comp(df_var, show_pdf=False)

    with warnings.catch_warnings(record=True) as caught:
        warnings.simplefilter("always")
        fig_pdf, ax_pdf = plot_comp(df_var, show_pdf=True)

    kde_deprecation_warnings = [
        str(item.message) for item in caught if "shade" in str(item.message).lower()
    ]
    assert kde_deprecation_warnings == []

    assert isinstance(fig_pdf, plt.Figure)
    assert len(ax_pdf.collections) > len(ax_base.collections)

    contour_sets = [
        coll for coll in ax_pdf.collections if isinstance(coll, QuadContourSet)
    ]
    assert len(contour_sets) == 1
    contour = contour_sets[0]
    assert contour.filled is True
    assert len(contour.levels) == 4
    assert contour.get_zorder() == 0
    assert len(contour.get_paths()) > 0

    # Regression statistics, equal 1:1 limits, and aspect ratio stay unchanged.
    assert (
        ax_pdf.get_legend().get_texts()[0].get_text()
        == ax_base.get_legend().get_texts()[0].get_text()
    )
    assert "n=200" in ax_pdf.get_legend().get_texts()[0].get_text()
    assert ax_pdf.get_xlim() == ax_pdf.get_ylim()
    assert ax_pdf.get_aspect() == 1.0

    # Confirm the figure renders to a valid non-empty PNG artefact.
    buf = io.BytesIO()
    fig_pdf.savefig(buf, format="png")
    png_bytes = buf.getvalue()
    assert png_bytes.startswith(b"\x89PNG\r\n\x1a\n")
    assert len(png_bytes) > 1000

    # Base figure also remains a valid matplotlib Figure.
    assert isinstance(fig_base, plt.Figure)


def test_plot_comp_show_pdf_fallback_column_names():
    """plot_comp(..., show_pdf=True) works when DataFrame columns are not Obs/Sim."""
    df_var = _make_sample_comparison_df(col_x="Observed", col_y="Simulated")

    fig, ax = plot_comp(df_var, show_pdf=True)

    assert isinstance(fig, plt.Figure)
    contour_sets = [coll for coll in ax.collections if isinstance(coll, QuadContourSet)]
    assert len(contour_sets) == 1
    assert contour_sets[0].filled is True
    assert ax.get_xlabel() == "Observed"
    assert ax.get_ylabel() == "Simulated"


def test_plot_comp_show_pdf_custom_kde_kws_without_mutating_caller_dict():
    """Custom kde_kws override defaults (including color/fill) without mutating caller input."""
    df_var = _make_sample_comparison_df()
    custom_kws = {"fill": False, "thresh": 0.1, "levels": 5, "color": "C2"}
    original_snapshot = dict(custom_kws)

    fig, ax = plot_comp(df_var, show_pdf=True, kde_kws=custom_kws)

    assert custom_kws == original_snapshot
    assert isinstance(fig, plt.Figure)
    contour_sets = [coll for coll in ax.collections if isinstance(coll, QuadContourSet)]
    assert len(contour_sets) == 1
    contour = contour_sets[0]
    assert contour.filled is False
    assert len(contour.levels) == 5
    assert contour.get_zorder() == 0


def test_plot_comp_show_pdf_aligned_array_weights_with_missing_rows():
    """Row-aligned array kde_kws (e.g. weights) remain aligned with df_var containing NaNs."""
    df_var = _make_sample_comparison_df()
    weights = np.linspace(1.0, 2.0, len(df_var))

    fig, ax = plot_comp(
        df_var,
        show_pdf=True,
        kde_kws={"fill": True, "thresh": 0.05, "levels": 4, "weights": weights},
    )

    assert isinstance(fig, plt.Figure)
    contour_sets = [coll for coll in ax.collections if isinstance(coll, QuadContourSet)]
    assert len(contour_sets) == 1
    contour = contour_sets[0]
    assert contour.filled is True
    assert len(contour.levels) == 4
    assert contour.get_zorder() == 0
    assert "n=200" in ax.get_legend().get_texts()[0].get_text()


def test_plot_comp_band_is_the_95_percent_confidence_of_the_line():
    """The half width is the t quantile times the standard error of the mean response."""
    df_var = _make_sample_comparison_df().dropna()
    _, ax = plot_comp(df_var)
    band = next(coll for coll in ax.collections if isinstance(coll, PolyCollection))
    corners = band.get_paths()[0].vertices
    x_max = df_var["Obs"].max()
    width = np.ptp(corners[np.isclose(corners[:, 0], x_max), 1])

    design = np.column_stack([np.ones(len(df_var)), df_var["Obs"]])
    coefs, (squares,), *_ = np.linalg.lstsq(design, df_var["Sim"], rcond=None)
    at_max = np.array([1, x_max])
    variance = squares / 198 * at_max @ np.linalg.inv(design.T @ design) @ at_max
    # 1.97202 is the 97.5 % quantile of the t distribution with 198 degrees of freedom.
    assert width == pytest.approx(2 * 1.97202 * np.sqrt(variance), rel=1e-4)


def test_plot_comp_level_is_the_share_of_probability_outside_the_contour():
    """A quarter of a normal distribution lies outside the contour at its own height."""
    rng = np.random.default_rng(2026)
    df_var = pd.DataFrame(rng.normal(size=(4000, 2)), columns=["Obs", "Sim"])
    _, ax = plot_comp(df_var, show_pdf=True, kde_kws={"levels": [0.25, 0.5]})
    (contour,) = [coll for coll in ax.collections if isinstance(coll, QuadContourSet)]
    # The density at that contour is the same share of the density at the centre.
    np.testing.assert_allclose(
        contour.levels, np.array([0.25, 0.5]) / (2 * np.pi), rtol=0.1
    )


@pytest.mark.parametrize("constant", [0.0, 3.0, 7.3])
def test_plot_comp_draws_no_density_of_constant_values(constant):
    """No density exists then; the points and the line are drawn all the same."""
    df_var = pd.DataFrame({"Obs": np.arange(20.0), "Sim": constant})
    _, ax = plot_comp(df_var, show_pdf=True, scatter_kws=None)
    assert not [coll for coll in ax.collections if isinstance(coll, QuadContourSet)]
    assert "n=20" in ax.get_legend().get_texts()[0].get_text()
