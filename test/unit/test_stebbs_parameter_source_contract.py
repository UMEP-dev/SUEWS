"""Pin the YAML validator-policy contract for model.physics.stebbs.parameters (#2694).

In a YAML run, the compiled kernel treats STEBBS_DEFAULT (1) and STEBBS_PROVIDED (2)
identically and runs the building parameters present in the YAML document.
On the YAML route, ``parameter_source`` / ``parameters`` is a validator-policy switch:
``default`` activates the archetype advisory checks and window-to-wall ratio 1 cleanup
suggestions, while ``provided`` skips archetype-replacement suggestions.
"""

from __future__ import annotations

import ast
import operator
import re
import warnings
from copy import deepcopy
from itertools import product
from pathlib import Path

import pytest
import yaml

from supy._env import trv_supy_module
from supy.data_model import SUEWSConfig
from supy.data_model.core.model import StebbsPhysics
from supy.data_model.core.read_when import never
from supy.data_model.validation import validate_config

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID"),
]

_REPO_ROOT = Path(__file__).resolve().parents[2]
_SAMPLE_CONFIG = trv_supy_module / "sample_data" / "sample_config.yml"
_FORTRAN_FILES = (
    _REPO_ROOT / "src" / "suews" / "src" / "suews_ctrl_driver.f95",
    _REPO_ROOT / "src" / "suews" / "src" / "suews_phys_stebbs.f95",
)
_STEBBS_CODE_RE = re.compile(r"\b(STEBBS_DEFAULT|STEBBS_PROVIDED)\b")


def _sample_stebbs_wwr1(parameter_source: str) -> dict:
    """Return a bundled sample copy with STEBBS on, WWR=1, and the chosen source."""
    data = yaml.safe_load(_SAMPLE_CONFIG.read_text(encoding="utf-8"))
    stebbs = data["model"]["physics"]["stebbs"]
    stebbs["enabled"] = True
    stebbs.pop("parameters", None)
    stebbs["parameter_source"] = parameter_source
    data["sites"][0]["properties"]["building_archetype"]["ratio_window_to_wall"] = {"value": 1.0}
    return data


def test_stebbs_parameters_declared_unread_and_description_states_validator_policy():
    """Schema declares parameters unread by the kernel and documents validator policy."""
    # ARRANGE
    field = StebbsPhysics.model_fields["parameters"]
    extra = field.json_schema_extra or {}
    read_when = extra["read_when"]
    description = (field.description or "").lower()

    # ACT / ASSERT
    assert read_when == never()
    assert "validator" in description
    assert "yaml" in description


def test_stebbs_default_and_provided_produce_identical_df_state_parameters():
    """Only the stebbsmethod code differs in df_state between default and provided."""
    # ARRANGE
    cfg_default = SUEWSConfig.from_dict(_sample_stebbs_wwr1("default"))
    cfg_provided = SUEWSConfig.from_dict(_sample_stebbs_wwr1("provided"))

    # ACT
    with warnings.catch_warnings():
        warnings.simplefilter("ignore", UserWarning)
        df_default = cfg_default.to_df_state()
        df_provided = cfg_provided.to_df_state()

    # ASSERT
    assert int(df_default["stebbsmethod", "0"].iloc[0]) == 1
    assert int(df_provided["stebbsmethod", "0"].iloc[0]) == 2
    other_cols = [c for c in df_default.columns if c != ("stebbsmethod", "0")]
    assert df_default[other_cols].equals(df_provided[other_cols])


def _fortran_statements(source):
    """Strip comments and assemble free-form continuations, retaining line numbers."""
    pending = ""
    start = 0
    for lineno, line in enumerate(source.splitlines(), start=1):
        # Preserve quoted strings (including doubled quotes) when removing comments.
        code = re.sub(
            r"'(''|[^'])*'|\"(\"\"|[^\"])*\"|!.*",
            lambda match: "" if match[0].startswith("!") else match[0],
            line,
        )
        code = code.strip()
        if not code:
            continue
        if not pending:
            start = lineno
        pending += " " + code.lstrip("&").rstrip("&").strip()
        if not code.endswith("&"):
            for statement in pending.split(";"):
                yield start, statement.strip().upper()
            pending = ""
    assert not pending, "Unterminated Fortran continuation"


def _boolean_value(node, values):
    """Evaluate only the Boolean grammar used by the kernel predicates."""
    if isinstance(node, ast.Name):
        return values[node.id]
    if isinstance(node, ast.BoolOp):
        terms = [_boolean_value(child, values) for child in node.values]
        if isinstance(node.op, ast.And):
            return all(terms)
        if isinstance(node.op, ast.Or):
            return any(terms)
    if isinstance(node, ast.UnaryOp) and isinstance(node.op, ast.Not):
        return not _boolean_value(node.operand, values)
    raise AssertionError(f"Unsupported predicate syntax: {ast.dump(node)}")


def _stebbs_comparison_values(text, comparison):
    """Evaluate a supported method comparison at the two active method codes."""
    operations = {
        "==": operator.eq,
        "/=": operator.ne,
        "<": operator.lt,
        ">": operator.gt,
        "<=": operator.le,
        ">=": operator.ge,
    }
    constants = {"STEBBS_DEFAULT": 1, "STEBBS_PROVIDED": 2}
    match = re.fullmatch(comparison, text)
    assert match, f"Unsupported STEBBS predicate: {text}"
    left, op, right = match.groups()
    if left in constants:
        left, right = right, left
        op = {"<": ">", ">": "<", "<=": ">=", ">=": "<="}.get(op, op)
    assert left.split("%")[-1] == "STEBBSMETHOD" and right in constants, f"Unsupported STEBBS comparison: {text}"
    return [operations[op](method, constants[right]) for method in (1, 2)]


def _assert_stebbs_predicate_symmetric(statement):
    """Prove equality for methods 1/2 for every valuation of other conditions.

    Unrelated comparisons are independent Boolean atoms: checking every valuation
    is conservative, even when some combinations cannot occur in the kernel.
    Unrecognised uses of the method or its constants fail closed.
    """
    statement = statement.upper()
    match = re.fullmatch(r"(?:ELSE\s*)?IF\s*\((.*)\)\s*THEN", statement)
    assert match, f"Unsupported STEBBS statement: {statement}"
    atoms = []

    def atom(match):
        text = re.sub(r"\s+", "", match[0])
        if text not in atoms:
            atoms.append(text)
        return f"p{atoms.index(text)}"

    operand = r"(?:[A-Z][A-Z0-9_]*(?:%[A-Z][A-Z0-9_]*)*|[0-9]+)"
    comparison = rf"({operand})\s*(==|/=|<=|>=|<|>)\s*({operand})"
    expression = re.sub(rf"ALLOCATED\s*\({operand}\)|{comparison}", atom, match[1])
    for fortran, python in ((".AND.", " and "), (".OR.", " or "), (".NOT.", " not ")):
        expression = expression.replace(fortran, python)
    tree = ast.parse(expression.strip(), mode="eval").body
    method_atoms = {}
    other_atoms = []
    for index, text in enumerate(atoms):
        name = f"p{index}"
        if not _STEBBS_CODE_RE.search(text) and "STEBBSMETHOD" not in text:
            other_atoms.append(name)
            continue
        method_atoms[name] = _stebbs_comparison_values(text, comparison)
    assert method_atoms, f"No recognised STEBBS comparisons: {statement}"
    for assignment in product((False, True), repeat=len(other_atoms)):
        values = dict(zip(other_atoms, assignment, strict=True))
        results = []
        for index in (0, 1):
            values.update({name: pair[index] for name, pair in method_atoms.items()})
            results.append(_boolean_value(tree, values))
        assert results[0] == results[1], f"Asymmetric STEBBS predicate: {statement}"


def test_stebbs_predicate_checker_rejects_asymmetric_branch():
    """Mentioning both constants does not make a mixed == / /= branch symmetric."""
    with pytest.raises(AssertionError, match="Asymmetric STEBBS predicate"):
        _assert_stebbs_predicate_symmetric(
            "IF (config%stebbsmethod == STEBBS_DEFAULT .OR. config%stebbsmethod /= STEBBS_PROVIDED) THEN"
        )


def test_fortran_kernel_treats_stebbs_default_and_provided_identically():
    """Every executable reference must prove Boolean equivalence for methods 1/2."""
    for path in _FORTRAN_FILES:
        checked = 0
        for lineno, statement in _fortran_statements(path.read_text(encoding="utf-8")):
            if re.match(r"USE\b|PARAMETER\s*\(", statement) or re.match(
                r"(?:INTEGER|REAL|LOGICAL|CHARACTER|COMPLEX|DOUBLE\s+PRECISION)"
                r"\b[^:]*\bPARAMETER\b",
                statement,
            ):
                continue
            if _STEBBS_CODE_RE.search(statement):
                try:
                    _assert_stebbs_predicate_symmetric(statement)
                except (AssertionError, SyntaxError, KeyError) as exc:
                    raise AssertionError(f"{path.name}:{lineno}: {exc}") from exc
                checked += 1
        assert checked, f"No executable STEBBS references checked in {path.name}"


def test_validator_applies_wwr_cleanup_only_under_default_parameter_source():
    """Validator emits WWR=1 cleanup suggestions for default and omits them for provided."""
    # ARRANGE
    data_default = _sample_stebbs_wwr1("default")
    data_provided = _sample_stebbs_wwr1("provided")

    # ACT
    report_default = validate_config(deepcopy(data_default), mode="public", forcing="off", science_fixes="suggest")
    report_provided = validate_config(deepcopy(data_provided), mode="public", forcing="off", science_fixes="suggest")

    # ASSERT
    wwr_default = [s for s in report_default.suggestions if s.rule_id == "wwr_wall_window_cleanup"]
    wwr_provided = [s for s in report_provided.suggestions if s.rule_id == "wwr_wall_window_cleanup"]
    assert len(wwr_default) > 0
    assert wwr_provided == []
