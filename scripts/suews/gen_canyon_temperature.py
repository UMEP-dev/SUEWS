"""Generate the street-canyon temperature constants and their parity fixture.

The output-only canyon temperature diagnostic (``module_phys_canyon_temperature``)
evaluates a frozen heated street-canyon profile scheme fitted to MicroHH LES in
the RSL-scalar project (UrbanClimateRisk-UCL/RSL-scalar). Its numbers are never
typed by hand: this script reads them from an RSL-scalar checkout and writes

* ``src/suews/src/suews_phys_canyon_temperature_data.f95``: the profile model
  (109 levels, mean profile, two EOF modes, 5 x 2 score regression) and the
  roof-level similarity table, ln|H/L| and dT/theta_* against B per sampled
  W/H, and the 8H/1H span factors of the roof-to-2H step, with the SHA-256
  of every source file and the source commit in its header;
* ``test/fixtures/canyon_temperature/parity.json``: outputs of the Python
  reference (``analysis/20261208-ustar-driven-suews-adapter.py``) at fixed
  inputs, used by ``test/physics/test_canyon_temperature.py``.

Usage::

    python scripts/suews/gen_canyon_temperature.py --source-root PATH [--check]

``PATH`` is an RSL-scalar checkout. ``--check`` regenerates both files in
memory and fails if they differ from the committed copies.
"""

from __future__ import annotations

import argparse
import hashlib
import importlib.util
import json
import math
from pathlib import Path
import subprocess
import sys

import numpy as np
import pandas as pd

ROOT = Path(__file__).resolve().parents[2]
FORTRAN_OUT = ROOT / "src" / "suews" / "src" / "suews_phys_canyon_temperature_data.f95"
FIXTURE_OUT = ROOT / "test" / "fixtures" / "canyon_temperature" / "parity.json"

MODEL_REL = (
    "results/generic-paper/microhh-full-range-20260811/full_range_heated_model.npz"
)
TABLE_REL = "results/generic-paper/roof-ustar-20261208/case_summary.csv"
SPAN_REL = "results/generic-paper/span-convergence-20261209/case_summary.csv"
SPAN_TARGET = "_span8H"
N_SPAN_CASES = 3
ADAPTER_REL = "analysis/20261208-ustar-driven-suews-adapter.py"
BASE_REL = "analysis/20260905-suews-profile-diagnostic.py"

# Gravitational acceleration used by the reference adapter (its ``G``). SUEWS
# itself uses 9.80665 elsewhere; the diagnostic keeps the value the scheme was
# defined with so that it reproduces the reference.
G_REFERENCE = 9.81
# von Karman constant of the LES Obukhov lengths and of the reference adapter
KAPPA_REFERENCE = 0.4
ANCHOR_Z_OVER_H = 2.0
ROOF_Z_OVER_H = 1.0

N_HEATED_CASES = 56

# Status names of the reference, mapped to the integer codes the kernel writes.
STATUS_CODES = {
    "ok": 0,
    "invalid_input": 1,
    "invalid_geometry": 2,
    "geometry_outside_support": 3,
    "anchor_outside_profile": 4,
    "nonpositive_ustar": 5,
    "nonpositive_flux": 6,
    "flux_below_support": 7,
    "flux_above_support": 8,
    "ok_with_unsupported_target_heights": 9,
}

# Fixed inputs for the parity fixture: height of buildings [m], W/H [-],
# QH [W m-2], air temperature at 2H [degC], friction velocity [m s-1],
# rho*cp [J m-3 K-1]. Aspect ratios off the sampled 0.5/1/1.5/2 nodes test the
# interpolation in W/H; the last rows exercise every reference status.
CASES = [
    # supported states
    (20.0, 1.0, 150.0, 22.3, 0.40, 1.19 * 1004.6),
    (12.5, 0.73, 60.0, 15.0, 0.30, 1220.0),
    (35.0, 1.37, 300.0, 30.0, 0.55, 1150.0),
    (8.0, 1.9, 25.0, 5.0, 0.20, 1280.0),
    (50.0, 0.5, 400.0, 28.0, 0.60, 1180.0),
    (15.0, 2.0, 5.0, 10.0, 0.15, 1250.0),
    (25.0, 1.25, 200.0, 18.0, 0.25, 1200.0),
    (10.0, 0.61, 90.0, 12.0, 0.15, 1230.0),
    (30.0, 1.73, 40.0, 3.0, 0.60, 1270.0),
    # one status each
    (20.0, 1.0, float("nan"), 20.0, 0.40, 1206.0),
    (0.0, 1.0, 100.0, 20.0, 0.40, 1206.0),
    (20.0, 2.5, 100.0, 20.0, 0.40, 1206.0),
    (20.0, 0.4, 100.0, 20.0, 0.40, 1206.0),
    (20.0, 1.0, 100.0, 20.0, 0.0, 1206.0),
    (20.0, 1.0, -5.0, 20.0, 0.40, 1206.0),
    (20.0, 1.0, 0.0, 20.0, 0.40, 1206.0),
    (40.0, 1.0, 1.0e-3, 20.0, 0.40, 1206.0),
    (40.0, 1.0, 2000.0, 20.0, 0.10, 1206.0),
    (500.0, 1.0, 300.0, 20.0, 0.80, 1206.0),
    (0.5, 1.0, 1000.0, 20.0, 0.30, 1206.0),
]


def sha256(path: Path) -> str:
    """Return the hex SHA-256 of a file."""
    return hashlib.sha256(path.read_bytes()).hexdigest()


def source_commit(root: Path) -> str:
    """Return the commit the source checkout is at."""
    result = subprocess.run(
        ["git", "-C", str(root), "rev-parse", "HEAD"],
        capture_output=True,
        text=True,
        check=False,
    )
    if result.returncode != 0:
        raise SystemExit(
            f"cannot read the source commit of {root}: {result.stderr.strip()}"
        )
    return result.stdout.strip()


def similarity_table(path: Path, case_names: set[str]) -> pd.DataFrame:
    """Mirror ``ustar_table`` of the reference adapter, with its checks."""
    cases = pd.read_csv(path)
    heated = cases[cases.case.isin(case_names)]
    if len(heated) != N_HEATED_CASES or len(case_names) != N_HEATED_CASES:
        raise SystemExit(f"expected {N_HEATED_CASES} heated cases, found {len(heated)}")
    if not ((heated.H_over_L_roof < 0).all() and (heated.theta_star_roof > 0).all()):
        raise SystemExit("heated cases must be unstable with upward heat flux")
    heated = heated.assign(ln_zeta=np.log(-heated.H_over_L_roof))
    return (
        heated
        .groupby(["W", "B"])
        .agg(ln_zeta=("ln_zeta", "mean"), R=("dT_over_theta_star_roof", "mean"))
        .reset_index()
    )


def span_table(span_path: Path, table_path: Path) -> pd.DataFrame:
    """Mirror ``span_correction_table`` of the reference adapter, with its checks."""
    span = pd.read_csv(span_path)
    span = span[span.case.str.endswith(SPAN_TARGET) & (span.B > 0)]
    base = pd.read_csv(table_path).set_index("case")
    rows = []
    for _, r in span.iterrows():
        ref = r.case[: -len(SPAN_TARGET)]
        if ref not in base.index:
            raise SystemExit(f"no 1H reference for {r.case}")
        b = base.loc[ref]
        same = b.W == r.W and np.isclose(b.B, r.B, rtol=1e-9)
        if not (same and np.isclose(b.U, r.U, rtol=1e-9)):
            raise SystemExit(f"1H reference {ref} does not match {r.case}")
        factor = r.fH_minus_f2H_scaled / b.fH_minus_f2H_scaled
        rows.append({"B": r.B, "factor": factor})
    table = pd.DataFrame(rows).sort_values("B").reset_index(drop=True)
    if len(table) != N_SPAN_CASES or not np.all(np.diff(table.B) > 0):
        raise SystemExit(f"expected {N_SPAN_CASES} distinct 8H span cases")
    return table


def load_sources(root: Path) -> dict:
    """Read and check the frozen model and the roof-level similarity table."""
    paths = {
        name: root / rel
        for name, rel in [
            ("model", MODEL_REL),
            ("table", TABLE_REL),
            ("span", SPAN_REL),
            ("adapter", ADAPTER_REL),
            ("base", BASE_REL),
        ]
    }
    for path in paths.values():
        if not path.is_file():
            raise SystemExit(f"missing source file: {path}")
    with np.load(paths["model"], allow_pickle=False) as model:
        data = {
            k: model[k].copy()
            for k in ["z_over_H", "mean_profile", "eof_modes", "score_regression"]
        }
        case_names = {str(n) for n in model["case_names"]}
    if (
        data["z_over_H"].shape != (109,)
        or data["eof_modes"].shape != (109, 2)
        or data["score_regression"].shape != (5, 2)
    ):
        raise SystemExit("unexpected shapes in the frozen profile model")
    if not np.all(np.diff(data["z_over_H"]) > 0):
        raise SystemExit("profile heights are not strictly increasing")
    if not data["z_over_H"][0] <= ANCHOR_Z_OVER_H <= data["z_over_H"][-1]:
        raise SystemExit("the 2H anchor lies outside the profile heights")
    table = similarity_table(paths["table"], case_names)
    aspects = sorted(map(float, table.W.unique()))
    ln_zeta, ln_b, ratio = [], [], []
    n_levels = None
    for w in aspects:
        group = table[table["W"] == w].sort_values("B")
        x = group.ln_zeta.to_numpy()
        if not np.all(np.diff(x) > 0):
            raise SystemExit(f"|H/L| not monotone in B at W/H={w}")
        if n_levels is None:
            n_levels = len(x)
        elif len(x) != n_levels:
            raise SystemExit("aspect ratios carry different numbers of forcing levels")
        ln_zeta.append(x)
        ln_b.append(np.log(group.B.to_numpy()))
        ratio.append(group.R.to_numpy())
    span = span_table(paths["span"], paths["table"])
    return {
        "paths": paths,
        "commit": source_commit(root),
        "hashes": {name: sha256(path) for name, path in paths.items()},
        "model": data,
        "aspects": np.array(aspects),
        "ln_zeta": np.array(ln_zeta).T,  # (levels, aspects)
        "ln_b": np.array(ln_b).T,
        "ratio": np.array(ratio).T,
        "span_ln_b": np.log(span.B.to_numpy()),
        "span_factor": span.factor.to_numpy(),
    }


def fortran_real(value: float) -> str:
    """Format a float as a 17-digit Fortran double literal."""
    if not math.isfinite(value):
        raise SystemExit("non-finite constant")
    return f"{value:.17e}".replace("e", "D")


def fortran_array(
    name: str, values: np.ndarray, shape: tuple[int, ...], unit: str
) -> list[str]:
    """Render a PARAMETER array; ``values`` are written in Fortran (column-major) order."""
    flat = np.asarray(values, dtype=float).ravel(order="F")
    dims = ", ".join(str(n) for n in shape)
    items = [fortran_real(v) for v in flat]
    lines = [
        f"   REAL(KIND(1D0)), PARAMETER, DIMENSION({dims}) :: {name} = RESHAPE([ & ! {unit}"
        if len(shape) > 1
        else f"   REAL(KIND(1D0)), PARAMETER, DIMENSION({dims}) :: {name} = [ & ! {unit}"
    ]
    for i in range(0, len(items), 3):
        chunk = ", ".join(items[i : i + 3])
        last = i + 3 >= len(items)
        lines.append(f"      {chunk}{'' if last else ','} &")
    lines.append(f"      ], [{dims}])" if len(shape) > 1 else "      ]")
    return lines


def render_fortran(src: dict) -> str:
    """Render the generated constants module."""
    m = src["model"]
    h = src["hashes"]
    rel = {
        "model": MODEL_REL,
        "table": TABLE_REL,
        "span": SPAN_REL,
        "adapter": ADAPTER_REL,
        "base": BASE_REL,
    }
    n_levels, n_aspects = src["ln_zeta"].shape
    lines = [
        "! GENERATED FILE - DO NOT EDIT.",
        "! Written by scripts/suews/gen_canyon_temperature.py from",
        "! UrbanClimateRisk-UCL/RSL-scalar at commit",
        f"!    {src['commit']}",
        "! Source files and their SHA-256:",
    ]
    for name in ["model", "table", "span", "adapter", "base"]:
        lines.append(f"!    {rel[name]}")
        lines.append(f"!       {h[name]}")
    lines += [
        "!",
        "! Frozen heated street-canyon temperature profile scheme (MicroHH LES):",
        "!    f(z/H) = MEAN_PROFILE + EOF_MODES . (d . SCORE_REGRESSION),",
        "!    d = [1, ln B, W/H, (W/H) ln B, (ln B)**2].",
        "! Roof-level similarity table: columns H_over_L_roof and",
        "! dT_over_theta_star_roof of case_summary.csv over the",
        f"! {N_HEATED_CASES} heated cases of the frozen model, averaged per (W/H, B);",
        "! stored as ln|H/L|, ln B and dT/theta_* per sampled W/H, B increasing.",
        "! Span factors: 8H/1H ratio of the roof-to-2H step in theta_* units",
        "! (column fH_minus_f2H_scaled) at W/H 1, against ln B; applied at every W/H",
        "! to the above-roof part of the profile only.",
        "MODULE module_phys_canyon_temperature_data",
        "   IMPLICIT NONE",
        "",
        "   PRIVATE",
        "   PUBLIC :: NZ_CANYON, NW_CANYON, NB_CANYON, Z_OVER_H_CANYON, MEAN_PROFILE_CANYON, &",
        "             EOF_MODES_CANYON, SCORE_REGRESSION_CANYON, ASPECT_RATIO_CANYON, &",
        "             LN_STABILITY_CANYON, LN_BUOYANCY_CANYON, DT_OVER_THETA_STAR_CANYON, &",
        "             Z_OVER_H_ANCHOR_CANYON, Z_OVER_H_ROOF_CANYON, GRAVITY_CANYON, KAPPA_CANYON, &",
        "             NS_CANYON, SPAN_LN_BUOYANCY_CANYON, SPAN_FACTOR_CANYON",
        "",
        f"   INTEGER, PARAMETER :: NZ_CANYON = {len(m['z_over_H'])} ! profile levels [-]",
        f"   INTEGER, PARAMETER :: NW_CANYON = {n_aspects} ! sampled aspect ratios [-]",
        f"   INTEGER, PARAMETER :: NB_CANYON = {n_levels} ! sampled buoyancy levels per aspect ratio [-]",
        f"   INTEGER, PARAMETER :: NS_CANYON = {len(src['span_factor'])} ! span-correction points [-]",
        "",
        f"   REAL(KIND(1D0)), PARAMETER :: GRAVITY_CANYON = {fortran_real(G_REFERENCE)} ! [m s-2]",
        f"   REAL(KIND(1D0)), PARAMETER :: KAPPA_CANYON = {fortran_real(KAPPA_REFERENCE)} ! [-]",
        f"   REAL(KIND(1D0)), PARAMETER :: Z_OVER_H_ANCHOR_CANYON = {fortran_real(ANCHOR_Z_OVER_H)} ! [-]",
        f"   REAL(KIND(1D0)), PARAMETER :: Z_OVER_H_ROOF_CANYON = {fortran_real(ROOF_Z_OVER_H)} ! [-]",
        "",
    ]
    lines += fortran_array("Z_OVER_H_CANYON", m["z_over_H"], (109,), "[-]")
    lines += fortran_array("MEAN_PROFILE_CANYON", m["mean_profile"], (109,), "[-]")
    lines += fortran_array("EOF_MODES_CANYON", m["eof_modes"], (109, 2), "[-]")
    lines += fortran_array(
        "SCORE_REGRESSION_CANYON", m["score_regression"], (5, 2), "[-]"
    )
    lines += fortran_array(
        "ASPECT_RATIO_CANYON", src["aspects"], (n_aspects,), "W/H [-]"
    )
    lines += fortran_array(
        "LN_STABILITY_CANYON", src["ln_zeta"], (n_levels, n_aspects), "ln|H/L| [-]"
    )
    lines += fortran_array(
        "LN_BUOYANCY_CANYON", src["ln_b"], (n_levels, n_aspects), "ln B [-]"
    )
    lines += fortran_array(
        "DT_OVER_THETA_STAR_CANYON",
        src["ratio"],
        (n_levels, n_aspects),
        "dT/theta_* [-]",
    )
    n_span = len(src["span_factor"])
    lines += fortran_array(
        "SPAN_LN_BUOYANCY_CANYON", src["span_ln_b"], (n_span,), "ln B [-]"
    )
    lines += fortran_array("SPAN_FACTOR_CANYON", src["span_factor"], (n_span,), "[-]")
    lines += ["", "END MODULE module_phys_canyon_temperature_data", ""]
    text = "\n".join(lines)
    if any(len(line) > 132 for line in lines):
        raise SystemExit("a generated line exceeds 132 columns")
    text.encode("ascii")
    return text


def load_reference(root: Path):
    """Import the Python reference adapter from the source checkout."""
    sys.path.insert(0, str(root / "analysis"))
    spec = importlib.util.spec_from_file_location(
        "canyon_reference_adapter", root / ADAPTER_REL
    )
    module = importlib.util.module_from_spec(spec)
    sys.modules[spec.name] = module
    spec.loader.exec_module(module)
    return module


def json_float(value) -> float | None:
    """Return a JSON-safe float, or None for a missing value."""
    value = float(value)
    return value if math.isfinite(value) else None


def render_fixture(src: dict, root: Path) -> str:
    """Render the parity fixture from reference evaluations."""
    reference = load_reference(root)
    diag = reference.UstarProfileDiagnostic(
        summary=src["paths"]["table"], model_path=src["paths"]["model"]
    )
    rows = []
    for height, aspect, qh, air, ustar, rho_cp in CASES:
        frame = pd.DataFrame({
            "qh_w_m2": [qh],
            "ustar_m_s": [ustar],
            "air_temperature_c": [air],
            "rho_cp_j_m3_k": [rho_cp],
        })
        out = diag.evaluate(
            frame, reference.UstarGeometry(height, aspect, 2.0 * height), [2.0]
        )
        status = str(out.status.iloc[0])
        rows.append({
            "inputs": {
                "height_building": height,
                "aspect_ratio": aspect,
                "qh": json_float(qh),
                "ustar": ustar,
                "temperature_anchor": air,
                "rho_cp": rho_cp,
                "height_target": 2.0,
            },
            "expected": {
                "status": status,
                "status_code": STATUS_CODES[status],
                "temperature_target": json_float(out["temperature_2m_c"].iloc[0]),
                "buoyancy": json_float(out.buoyancy.iloc[0]),
                "delta_temperature": json_float(out.delta_t_k.iloc[0]),
            },
        })
    statuses = {row["expected"]["status"] for row in rows}
    # the anchor is always 2H here, which the profile covers
    missing = set(STATUS_CODES) - statuses - {"anchor_outside_profile"}
    if missing:
        raise SystemExit(f"fixture misses statuses: {sorted(missing)}")
    payload = {
        "description": "Outputs of the RSL-scalar friction-velocity-driven SUEWS adapter at "
        "fixed inputs; anchor at 2H, target 2 m above ground. null marks a missing value.",
        "generator": "scripts/suews/gen_canyon_temperature.py",
        "source_repository": "UrbanClimateRisk-UCL/RSL-scalar",
        "source_commit": src["commit"],
        "source_sha256": {
            rel: src["hashes"][name]
            for name, rel in [
                ("model", MODEL_REL),
                ("table", TABLE_REL),
                ("span", SPAN_REL),
                ("adapter", ADAPTER_REL),
                ("base", BASE_REL),
            ]
        },
        "status_codes": STATUS_CODES,
        "constants": {
            "gravity": G_REFERENCE,
            "kappa": KAPPA_REFERENCE,
            "z_over_h_anchor": ANCHOR_Z_OVER_H,
            "z_over_h_roof": ROOF_Z_OVER_H,
            "span_buoyancy": [float(math.exp(v)) for v in src["span_ln_b"]],
            "span_factor": [float(v) for v in src["span_factor"]],
        },
        "cases": rows,
    }
    return json.dumps(payload, indent=2, allow_nan=False) + "\n"


def main() -> int:
    """Write or check the generated module and fixture."""
    parser = argparse.ArgumentParser(description=__doc__.split("\n\n")[0])
    parser.add_argument(
        "--source-root",
        type=Path,
        required=True,
        help="RSL-scalar checkout holding the frozen model",
    )
    parser.add_argument(
        "--check",
        action="store_true",
        help="fail if the committed files differ from a regeneration",
    )
    args = parser.parse_args()
    root = args.source_root.resolve()
    src = load_sources(root)
    outputs = {FORTRAN_OUT: render_fortran(src), FIXTURE_OUT: render_fixture(src, root)}
    if args.check:
        stale = [
            p for p, text in outputs.items() if not p.is_file() or p.read_text() != text
        ]
        for path in stale:
            print(f"[X] stale: {path.relative_to(ROOT)}")
        if stale:
            return 1
        print("[OK] canyon temperature constants and fixture are up to date")
        return 0
    for path, text in outputs.items():
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(text)
        print(f"wrote {path.relative_to(ROOT)}")
    return 0


if __name__ == "__main__":
    sys.exit(main())
