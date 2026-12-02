"""The suews.io benchmark pages must agree with the committed results.

The pages under ``site/benchmark/`` are hand-maintained HTML with the
per-release statistics embedded as JavaScript constants and as static cells.
These tests hold every number, release list, provenance row and colour key on
those pages to ``benchmark/results/index.json``, so a recorded release that
is not carried through to the pages (or a page edit that drifts from the
data) fails here instead of reaching readers.
"""

from __future__ import annotations

import html
from itertools import pairwise
import json
from pathlib import Path
import re

import pytest

pytestmark = pytest.mark.contract("C-TOOLING")

REPO = Path(__file__).resolve().parents[2]
INDEX = json.loads((REPO / "benchmark/results/index.json").read_text(encoding="utf-8"))
SUITE_HTML = (REPO / "site/benchmark/index.html").read_text(encoding="utf-8")
KCL_HTML = (REPO / "site/benchmark/uk-lo-kcl/index.html").read_text(encoding="utf-8")

FLUXES = ["Kup", "Lup", "QN", "QH", "QE"]
SEASONS = ["DJF", "MAM", "JJA", "SON"]
HEIGHTS = ["6.5", "12.5", "16.0"]
WINDOWS = ["Jan-Mar", "Apr-Jun"]
TOL = 0.05  # display threshold stated on both pages

# Sandbox record holding the fabricated supply-proof dataset
# (.github/workflows/benchmark-regression.yml); never the reproduction data.
SYNTHETIC_SANDBOX_RECID = "508290"


def _vkey(v: str) -> tuple[int, ...]:
    return tuple(int(p) for p in v.split("."))


VERSIONS = sorted(INDEX["versions"], key=_vkey)
LATEST = VERSIONS[-1]


def _js_const(name: str) -> dict:
    m = re.search(rf"const {name} = (\{{.*?\}});\n", KCL_HTML)
    assert m, f"const {name} not found on the KCL page"
    return json.loads(m.group(1))


def _num(text: str) -> float:
    t = html.unescape(re.sub(r"<[^>]+>", "", text)).strip()
    return float(t.replace("\u2212", "-").replace("+", ""))


def _cell(attr: str, key: str) -> str:
    m = re.search(rf'{attr}="{re.escape(key)}"[^>]*>([^<]*)<', KCL_HTML)
    assert m, f"{attr}={key} not found"
    return m.group(1)


BENCH = _js_const("BENCH")
RSL = _js_const("RSL")


def test_embedded_release_list_matches_index():
    """Release buttons and JS constants list exactly the recorded releases."""
    assert list(BENCH) == VERSIONS
    assert list(RSL) == VERSIONS
    buttons = re.findall(
        r'class="bm-release" type="button" data-ver="([^"]+)"', KCL_HTML
    )
    assert buttons == VERSIONS
    assert f'const CMP_LATEST = "{LATEST}"' in KCL_HTML
    assert f'render("{LATEST}")' in KCL_HTML


@pytest.mark.parametrize("ver", VERSIONS)
def test_embedded_energy_balance_matches_index(ver):
    """Embedded BENCH values equal the recorded energy-balance statistics."""
    rec = INDEX["versions"][ver]
    for f in FLUXES:
        full = rec["full"][f]
        assert BENCH[ver]["full"][f] == [full["MAE"], full["MBE"], full["n"]], (ver, f)
        seas = [rec["seasonal"][f][s]["MAE"] for s in SEASONS]
        assert BENCH[ver]["seas"][f] == seas, (ver, f)


@pytest.mark.parametrize("ver", VERSIONS)
def test_embedded_rsl_matches_index(ver):
    """Embedded RSL values equal the recorded air-temperature statistics."""
    stats = INDEX["versions"][ver]["rsl"]["stats"]
    for h in HEIGHTS:
        full = stats[h]["full"]["all"]
        win = [stats[h]["window"][w]["MAE"] for w in WINDOWS]
        assert RSL[ver][h] == [full["MAE"], full["MBE"], full["n"], *win], (ver, h)


def test_static_release_matrix_matches_index():
    """The across-release MAE matrix shows the recorded full-period MAE."""
    m = re.search(r'class="bm-matrix bm-matrix-releases".*?</div>\s*<p', KCL_HTML, re.S)
    assert m
    block = m.group(0)
    heads = re.findall(r'<div class="col-h" role="columnheader">([^<]+)</div>', block)
    assert heads == VERSIONS
    cells = [
        float(c)
        for c in re.findall(r'<div class="bm-cell num"[^>]*>([^<]+)</div>', block)
    ]
    expect = [INDEX["versions"][v]["full"][f]["MAE"] for f in FLUXES for v in VERSIONS]
    assert cells == expect


def test_static_latest_cells_match_index():
    """The no-JavaScript fallback shows the latest release."""
    rec = INDEX["versions"][LATEST]
    for f in FLUXES:
        assert _num(_cell("data-cell", f"{f}:MAE")) == rec["full"][f]["MAE"]
        assert _num(_cell("data-cell", f"{f}:MBE")) == rec["full"][f]["MBE"]
        assert int(_cell("data-cell", f"{f}:n")) == rec["full"][f]["n"]
        for i, s in enumerate(SEASONS):
            assert _num(_cell("data-seas", f"{f}:{i}")) == rec["seasonal"][f][s]["MAE"]
    stats = rec["rsl"]["stats"]
    for h in HEIGHTS:
        assert _num(_cell("data-rcell", f"{h}:MAE")) == stats[h]["full"]["all"]["MAE"]
        assert _num(_cell("data-rcell", f"{h}:MBE")) == stats[h]["full"]["all"]["MBE"]
        assert int(_cell("data-rcell", f"{h}:n")) == stats[h]["full"]["all"]["n"]
        for i, w in enumerate(WINDOWS):
            assert _num(_cell("data-rwin", f"{h}:{i}")) == stats[h]["window"][w]["MAE"]


def test_release_counts_and_latest_label():
    """Release counts and the latest-release label follow the index."""
    n = len(VERSIONS)
    words = {6: "six", 7: "seven", 8: "eight"}
    assert f"releases <b>{n}</b>" in KCL_HTML
    assert f"latest <b>v{LATEST}</b>" in KCL_HTML
    assert f"all {words[n]} benchmarked releases" in KCL_HTML
    assert f"London, across {words[n]} releases" in SUITE_HTML
    assert f'<span class="bm-site-release">v{LATEST}</span>' in SUITE_HTML


def test_provenance_table_matches_index():
    """The release provenance table restates index.json, row by row."""
    rows = re.findall(
        r'<tr data-ver="([^"]+)"><td>([^<]+)</td><td>([^<]+)</td><td>([^<]+)</td>'
        r"<td>([^<]+)</td><td>([^<]+)</td></tr>",
        KCL_HTML,
    )
    assert [r[0] for r in rows] == VERSIONS
    for ver, shown, schema, pandas, fp, rsl_fp in rows:
        assert shown == ver, ver
        rec = INDEX["versions"][ver]
        want_schema = rec["config_schema"] or "none (pre-versioning)"
        assert schema == want_schema, ver
        assert pandas == rec["pandas"], ver
        assert fp == rec["fingerprint"][:8], ver
        assert rsl_fp == rec["rsl"]["fingerprint"][:8], ver
    shared = INDEX["shared_inputs"]
    for key in ("obs_hash", "forcing_hash", "rsl_obs_hash"):
        assert f'<span class="mono">{shared[key][:8]}</span>' in KCL_HTML, key


def test_largest_full_period_mae_shift_is_stated_correctly():
    """The verdict states the true largest full-period MAE shift."""
    shifts = [
        abs(
            INDEX["versions"][b]["full"][f]["MAE"]
            - INDEX["versions"][a]["full"][f]["MAE"]
        )
        for a, b in pairwise(VERSIONS)
        for f in FLUXES
    ]
    assert max(shifts) == pytest.approx(0.03, abs=1e-9)
    spans = {
        f: max(INDEX["versions"][v]["full"][f]["MAE"] for v in VERSIONS)
        - min(INDEX["versions"][v]["full"][f]["MAE"] for v in VERSIONS)
        for f in FLUXES
    }
    assert max(spans.values()) == pytest.approx(0.03, abs=1e-9)
    assert max(spans, key=spans.get) == "QE"
    assert (
        'moves by at most <b style="font-style:normal;color:var(--text-primary)">'
        "0.03&nbsp;W&nbsp;m<sup>&minus;2</sup></b> (Q<sub>E</sub>)" in KCL_HTML
    )
    assert (
        "essentially unchanged across releases (within 0.03&nbsp;W&nbsp;m" in KCL_HTML
    )


def test_suite_minibar_matches_latest_vs_previous():
    """The suite minibar counts the latest-vs-previous changes correctly."""
    prev, cur = INDEX["versions"][VERSIONS[-2]], INDEX["versions"][LATEST]
    deltas = []
    for f in FLUXES:
        deltas.append(round(cur["full"][f]["MAE"] - prev["full"][f]["MAE"], 2))
        deltas += [
            round(cur["seasonal"][f][s]["MAE"] - prev["seasonal"][f][s]["MAE"], 2)
            for s in SEASONS
        ]
    for h in HEIGHTS:
        p, c = prev["rsl"]["stats"][h], cur["rsl"]["stats"][h]
        deltas.append(round(c["full"]["all"]["MAE"] - p["full"]["all"]["MAE"], 2))
        deltas += [
            round(c["window"][w]["MAE"] - p["window"][w]["MAE"], 2) for w in WINDOWS
        ]
    better = sum(d < -TOL for d in deltas)
    worse = sum(d > TOL for d in deltas)
    same = len(deltas) - better - worse
    assert len(deltas) == 34
    label = f"across {len(deltas)} cases: {better} better, {same} same, {worse} worse"
    assert label in SUITE_HTML


@pytest.mark.parametrize("page", ["suite", "kcl"])
def test_no_link_to_synthetic_sandbox_record(page):
    """The synthetic supply-proof record is never offered as reproduction data."""
    text = SUITE_HTML if page == "suite" else KCL_HTML
    assert SYNTHETIC_SANDBOX_RECID not in text


def test_every_shaded_panel_has_a_key():
    """Each colour-coded panel carries a visible key."""
    # across-release matrix, compare panel, EB bars, season matrix,
    # RSL window matrix, RSL bars
    assert KCL_HTML.count('<div class="bm-key"') == 6
    assert SUITE_HTML.count('<div class="bm-key"') == 1
    # The RSL bar key sits directly under the pooled bar table, before the
    # window matrix, so each RSL panel carries its own key underneath it.
    assert re.search(
        r'data-rcell="6\.5:n">[^<]*</span>\s*</div>\s*</div>\s*'
        r'<div class="bm-key"><span class="bm-key-label">Key</span>'
        r'<span class="bm-key-ramp bar">[^\n]*\n\s*'
        r'<div class="bm-matrix bm-matrix-2"',
        KCL_HTML,
    )
    # Decorative swatches are hidden; the key's text stays readable.
    for text in (KCL_HTML, SUITE_HTML):
        assert '<div class="bm-key" aria-hidden' not in text
        keys = re.findall(r'<div class="bm-key">.*?</div>', text)
        assert keys and all("<i></i>" not in k for k in keys)


@pytest.mark.parametrize("page", ["suite", "kcl"])
def test_no_unqualified_eddy_covariance_claim(page):
    """Kup, Lup and QN are radiometer measurements, not eddy covariance."""
    text = SUITE_HTML if page == "suite" else KCL_HTML
    assert "against eddy-covariance observations" not in text
    assert "Eddy-covariance fluxes, Kc1" not in text
