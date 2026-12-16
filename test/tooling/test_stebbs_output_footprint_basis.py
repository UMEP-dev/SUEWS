"""Check that every STEBBS ``_FA`` output is a flux per building footprint area.

The registry descriptions say "per building footprint area" (gh#2817). This
test reads the STEBBS kernel source and confirms that the claim holds for each
``_FA`` column: the column sits where the kernel writes a ``*_tstepFA`` value,
that value is carried to the output line under the same name through
``tstep``, ``energy_exchanges`` and ``suewsstebbscouple``, and the kernel forms it by
dividing a per-timestep energy total by ``timestep`` and the building
footprint area, or from other such values.
"""

import ast
from pathlib import Path
import re

import pytest

pytestmark = [pytest.mark.tooling, pytest.mark.contract("C-OUTPUT")]

ROOT = Path(__file__).resolve().parents[2]
STEBBS_SOURCE = ROOT / "src/suews/src/suews_phys_stebbs.f95"
STEBBS_REGISTRY = ROOT / "src/supy/data_model/output/stebbs_vars.py"


def _registry_defs():
    """Read STEBBS_VARIABLE_DEFS without importing supy (tooling lane)."""
    module = ast.parse(STEBBS_REGISTRY.read_text(encoding="utf-8"))
    for node in module.body:
        if isinstance(node, ast.Assign) and any(
            isinstance(target, ast.Name) and target.id == "STEBBS_VARIABLE_DEFS"
            for target in node.targets
        ):
            return ast.literal_eval(node.value)
    raise AssertionError(f"STEBBS_VARIABLE_DEFS not found in {STEBBS_REGISTRY}")


STEBBS_VARIABLE_DEFS = _registry_defs()
FOOTPRINT_BASIS = "per building footprint area"
# Dimensionless conversions from delivered heat to energy consumption.
EFFICIENCIES = {
    "heating_efficiency_air",
    "coeff_performance_cooling",
    "heating_efficiency_water",
}


def _code(text):
    """Return Fortran source with comments removed and continuations joined."""
    code = "\n".join(line.split("!", 1)[0] for line in text.splitlines())
    return re.sub(r"&[ \t]*\n[ \t]*&?", " ", code)


def _items(text):
    """Split a comma-separated Fortran list, ignoring continuation marks."""
    return [item.strip() for item in text.replace("&", " ").split(",") if item.strip()]


def _section(code, start, end):
    match = re.search(start + r"(.*?)" + end, code, re.S)
    assert match is not None, f"{start!r} not found in {STEBBS_SOURCE.name}"
    return match[1]


@pytest.fixture(scope="module")
def code():
    return _code(STEBBS_SOURCE.read_text(encoding="utf-8"))


@pytest.fixture(scope="module")
def output_line(code):
    """Names written to dataOutLineSTEBBS, in column order."""
    return _items(_section(code, r"dataOutLineSTEBBS = \[", r"\]"))


def test_registry_fa_columns_are_kernel_tstepfa_values(output_line):
    """Each ``_FA`` column sits where the kernel writes a ``*_tstepFA`` value."""
    assert len(output_line) == len(STEBBS_VARIABLE_DEFS)
    registry_fa = [name.endswith("_FA") for name, *_ in STEBBS_VARIABLE_DEFS]
    kernel_fa = [name.endswith("_tstepFA") for name in output_line]
    assert registry_fa == kernel_fa
    assert any(registry_fa)


def test_every_fa_description_states_the_footprint_basis():
    """Every ``_FA`` description name the basis, and nothing else claims it."""
    for name, unit, description, _ in STEBBS_VARIABLE_DEFS:
        if name.endswith("_FA"):
            assert unit == "W m-2", name
            assert FOOTPRINT_BASIS in description, name
        else:
            assert "footprint" not in description, name


def test_couple_outputs_reach_the_output_line_under_their_names(code):
    """``suewsstebbscouple`` hands each ``*_tstepFA`` back to the same name."""
    dummies = _items(_section(code, r"SUBROUTINE suewsstebbscouple\(", r"\)"))
    actuals = _items(_section(code, r"CALL suewsstebbscouple\(", r"\)\s*\n"))
    assert len(dummies) == len(actuals)
    passed = {dummy for dummy, actual in zip(dummies, actuals) if dummy.endswith("_tstepFA")}
    for dummy, actual in zip(dummies, actuals):
        if dummy.endswith("_tstepFA"):
            assert actual == dummy
    assert passed == {name for name in _items(
        _section(code, r"dataOutLineSTEBBS = \[", r"\]")
    ) if name.endswith("_tstepFA")}


def test_tstep_outputs_reach_the_couple_under_their_names(code):
    """Each ``*_tstepFA`` dummy of ``tstep`` arrives in the couple under the same name."""
    dummies = _items(_section(code, r"SUBROUTINE tstep\(", r"\)"))
    actuals = _items(_section(code, r"CALL tstep\(", r"\)\s*\n"))
    assert len(dummies) == len(actuals)
    assert actuals[dummies.index("Afootprint")] == "self%a_footprint"

    unpacked = dict(
        (int(index), local)
        for local, index in re.findall(
            r"^\s*(\w+_tstepFA)\s*=\s*self%energy_exchanges\((\d+)\)\s*$", code, re.M
        )
    )
    copied = set(re.findall(r"^\s*(\w+_tstepFA)\s*=\s*self%\1\s*$", code, re.M))

    reached = set()
    for dummy, actual in zip(dummies, actuals):
        if not dummy.endswith("_tstepFA"):
            continue
        exchange = re.fullmatch(r"self%energy_exchanges\((\d+)\)", actual)
        if exchange is not None:
            assert unpacked[int(exchange[1])] == dummy
        else:
            assert actual == f"self%{dummy}"
            assert dummy in copied
        reached.add(dummy)
    assert reached == {name for name in _items(
        _section(code, r"dataOutLineSTEBBS = \[", r"\]")
    ) if name.endswith("_tstepFA")}


def test_tstep_forms_each_output_per_footprint_area(code, output_line):
    """Each value is a total over timestep and Afootprint, or built from such values."""
    body = _section(code, r"END DO looptime", r"END SUBROUTINE tstep")
    assignments = {}
    for target, expression in re.findall(r"^\s*(\w+_tstepFA)\s*=\s*(.+?)\s*$", body, re.M):
        assignments.setdefault(target, []).append(expression)

    per_footprint = set()
    for target, expressions in assignments.items():
        if all(
            re.fullmatch(r"(\w+)_tstepTotal\s*/\s*timestep\s*/\s*Afootprint", expr)
            and expr.startswith(target.removesuffix("FA") + "Total")
            for expr in expressions
        ):
            per_footprint.add(target)

    # Derived values may combine footprint values and dimensionless efficiencies.
    changed = True
    while changed:
        changed = False
        for target, expressions in assignments.items():
            if target in per_footprint:
                continue
            names = {
                name
                for expr in expressions
                for name in re.findall(r"[A-Za-z_]\w*", expr)
            }
            if names <= per_footprint | EFFICIENCIES:
                per_footprint.add(target)
                changed = True

    outputs = {name for name in output_line if name.endswith("_tstepFA")}
    assert outputs <= per_footprint, sorted(outputs - per_footprint)


def test_footprint_area_is_the_archetype_footprint(code):
    """``a_footprint`` is the building archetype's footprint area."""
    assert re.search(
        r"^\s*self%a_footprint\s*=\s*building_archtype%footprint_area\s*$", code, re.M
    )
