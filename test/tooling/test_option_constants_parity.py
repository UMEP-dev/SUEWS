"""Keep physics option selector codes identical across the bridge."""

import ast
from pathlib import Path
import re

import pytest

pytestmark = [pytest.mark.tooling, pytest.mark.contract("C-BIND", "C-SCHEMA")]

ROOT = Path(__file__).resolve().parents[2]
# Python side: an Enum class name, or (class, field, {member: bound}) for an
# option the data model keeps as a bounded integer field rather than an Enum.
FAMILIES = (
    ("NETRAD", "NetRadiationMethod", "NetRadiationMethod"),
    ("SHM", "StorageHeatMethod", "StorageHeatMethod"),
    ("OHM_QF", "OhmIncQf", "OhmIncQf"),
    ("DIAG", "DiagFlag", ("ModelControl", "diag_qs", {"off": "ge", "on": "le"})),
    ("STEBBS", "StebbsMethod", "StebbsMethod"),
    ("RC", "RcMethod", "RCMethod"),
    ("SETPOINT", "SetpointMethod", "SetpointMethod"),
    ("SNOW", "SnowUse", "SnowUse"),
    ("SMD", "SmdMethod", "SMDMethod"),
    ("WATER_USE", "WaterUseMethod", "WaterUseMethod"),
    (
        "EVAP",
        "EvapMethod",
        ("ModelPhysics", "evapmethod", {"rutter": "ge", "shuttleworth": "le"}),
    ),
    ("LAI", "LaiMethod", "LAIMethod"),
    ("EHC_COUPLING", "EhcSurfaceCoupling", "EHCSurfaceCoupling"),
    ("EHC_STABILITY", "EhcStabilityControl", "EHCStabilityControl"),
    ("Z0M", "MomentumRoughnessMethod", "MomentumRoughnessMethod"),
    ("Z0H", "HeatRoughnessMethod", "HeatRoughnessMethod"),
    ("STABILITY", "StabilityMethod", "StabilityMethod"),
    ("RSL_METHOD", "RslMethod", "RSLMethod"),
    ("RSL_LEVEL", "RslLevel", "RSLLevel"),
    ("FAI", "FaiMethod", "FAIMethod"),
)

# Members that exist on only one side, stated so that any change to them
# fails here. "python_only" are codes the data model lists as reserved and
# rejects at validation, for which the kernel has no scheme; "kernel_only"
# are codes the kernel implements but the data model does not list.
KNOWN_GAPS = {
    "Z0M": {"python_only": {"alternative": 5}, "kernel_only": {}},
    "STABILITY": {
        "python_only": {"notused": 0, "notused2": 1},
        "kernel_only": {"chengbrutsaert": 5},
    },
}


def _normalise(name):
    return name.replace("_", "").lower().replace("ohmwithoutqf", "ohm")


@pytest.mark.parametrize("prefix,rust_name,python_name", FAMILIES)
def test_option_codes_match_across_layers(prefix, rust_name, python_name):
    """Compare full named member sets, so missing or swapped codes fail too."""
    fortran = (ROOT / "src/suews/src/suews_ctrl_const.f95").read_text(encoding="utf-8")
    module = re.search(
        r"^MODULE module_ctrl_const_options\s*$(.*?)^END MODULE module_ctrl_const_options",
        fortran,
        re.M | re.S,
    )
    assert module is not None
    f_codes = {
        _normalise(name): int(code)
        for name, code in re.findall(
            rf"INTEGER, PARAMETER, PUBLIC :: {prefix}_(\w+) = (\d+)", module[1]
        )
    }
    rust = (ROOT / "src/suews_bridge/src/option_codes.rs").read_text(encoding="utf-8")
    enum = re.search(rf"pub enum {rust_name} \{{(.*?)\}}", rust, re.S)
    assert enum is not None
    r_codes = {
        _normalise(name): int(code)
        for name, code in re.findall(r"(\w+)\s*=\s*(\d+),", enum[1])
    }
    model = ast.parse(
        (ROOT / "src/supy/data_model/core/model.py").read_text(encoding="utf-8")
    )
    classes = {node.name: node for node in model.body if isinstance(node, ast.ClassDef)}
    if isinstance(python_name, tuple):
        # A bounded integer field, not a Python Enum: its bounds are the codes.
        class_name, field_name, members = python_name
        field = next(
            node
            for node in classes[class_name].body
            if isinstance(node, ast.AnnAssign) and node.target.id == field_name
        )
        bounds = {
            kw.arg: ast.literal_eval(kw.value)
            for kw in field.value.keywords
            if kw.arg in {"ge", "le"}
        }
        p_codes = {member: bounds[bound] for member, bound in members.items()}
    else:
        p_codes = {
            _normalise(node.targets[0].id): ast.literal_eval(node.value)
            for node in classes[python_name].body
            if isinstance(node, ast.Assign)
        }
    assert f_codes
    if prefix in KNOWN_GAPS:
        _assert_codes_match_with_gaps(KNOWN_GAPS[prefix], f_codes, r_codes, p_codes)
    else:
        assert f_codes == r_codes == p_codes


def _assert_codes_match_with_gaps(gaps, f_codes, r_codes, p_codes):
    """Fortran and Rust agree exactly; Python differs only by the stated gaps."""
    python_only = gaps["python_only"]
    kernel_only = gaps["kernel_only"]
    assert f_codes == r_codes
    assert {k: v for k, v in p_codes.items() if k in python_only} == python_only
    assert {k: v for k, v in f_codes.items() if k in kernel_only} == kernel_only
    assert not python_only.keys() & f_codes.keys()
    assert not kernel_only.keys() & p_codes.keys()
    shared_python = {k: v for k, v in p_codes.items() if k not in python_only}
    shared_kernel = {k: v for k, v in f_codes.items() if k not in kernel_only}
    assert shared_python == shared_kernel


def _fortran_option_constants(prefix):
    fortran = (ROOT / "src/suews/src/suews_ctrl_const.f95").read_text(encoding="utf-8")
    module = re.search(
        r"^MODULE module_ctrl_const_options\s*$(.*?)^END MODULE module_ctrl_const_options",
        fortran,
        re.M | re.S,
    )
    assert module is not None
    return {
        _normalise(name): int(code)
        for name, code in re.findall(
            rf"INTEGER, PARAMETER, PUBLIC :: {prefix}_(\w+) = (\d+)", module[1]
        )
    }


def test_emissions_codes_match_across_layers():
    """Check the emissions digits by name, then every code they compose.

    ``EmissionsMethod`` is packed as ``base * biogenic + heat``. Fortran and
    Rust name the two whole codes, the base and both digits; the Python enum
    lists the composed codes, whose legacy member names (``J19`` for 4) do not
    follow the digits, so it is compared by value.
    """
    rust = (ROOT / "src/suews_bridge/src/option_codes.rs").read_text(encoding="utf-8")
    r_whole = {
        _normalise(name): int(code)
        for name, code in re.findall(r"pub const EMISSIONS_(\w+): i32 = (\d+);", rust)
    }
    f_whole = _fortran_option_constants("EMISSIONS")
    assert f_whole == r_whole == {"observed": 0, "stebbs": 7, "packbase": 10}

    digits = {}
    for prefix, rust_name in (("QF_HEAT", "QfHeat"), ("BIOCO2", "BioCo2")):
        enum = re.search(rf"pub enum {rust_name} \{{(.*?)\}}", rust, re.S)
        assert enum is not None
        r_codes = {
            _normalise(name): int(code)
            for name, code in re.findall(r"(\w+)\s*=\s*(\d+),", enum[1])
        }
        f_codes = _fortran_option_constants(prefix)
        assert f_codes
        assert f_codes == r_codes
        digits[prefix] = set(f_codes.values())

    model = ast.parse(
        (ROOT / "src/supy/data_model/core/model.py").read_text(encoding="utf-8")
    )
    emissions = next(
        node
        for node in model.body
        if isinstance(node, ast.ClassDef) and node.name == "EmissionsMethod"
    )
    p_codes = {
        ast.literal_eval(node.value)
        for node in emissions.body
        if isinstance(node, ast.Assign)
    }
    composed = {
        f_whole["packbase"] * biogenic + heat
        for biogenic in digits["BIOCO2"]
        for heat in digits["QF_HEAT"]
    }
    assert p_codes == {f_whole["observed"], f_whole["stebbs"]} | composed
