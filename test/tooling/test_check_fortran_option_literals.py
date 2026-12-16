"""Tests for scripts/lint/check_fortran_option_literals.py.

The lint is a ratchet, so both directions are exercised: a count above the
baseline must fail, and so must a count below it (a stale baseline would let
bare option codes come back). The counter is checked against the comparison
forms the kernel uses and against the near misses it must not count. The live
source tree is checked too, so a new bare option code in ``src/suews/src``
fails here as well as in CI.
"""

from __future__ import annotations

import importlib.util
import json
from pathlib import Path
import sys

import pytest

pytestmark = [pytest.mark.tooling, pytest.mark.contract("C-TOOLING")]


REPO_ROOT = Path(__file__).resolve().parents[2]
SCRIPT_PATH = REPO_ROOT / "scripts" / "lint" / "check_fortran_option_literals.py"
SCRIPT_SPEC = importlib.util.spec_from_file_location(
    "check_fortran_option_literals", SCRIPT_PATH
)
assert SCRIPT_SPEC is not None
assert SCRIPT_SPEC.loader is not None
check_option_literals = importlib.util.module_from_spec(SCRIPT_SPEC)
sys.modules[SCRIPT_SPEC.name] = check_option_literals
SCRIPT_SPEC.loader.exec_module(check_option_literals)


TYPE_SOURCE = """\
MODULE module_ctrl_type
   IMPLICIT NONE
   TYPE, PUBLIC :: SUEWS_CONFIG
      INTEGER :: StabilityMethod = 0 ! method to calculate atmospheric stability [-]
      INTEGER :: RSLLevel = 0
      LOGICAL :: flag_test = .FALSE.
      REAL(KIND(1D0)) :: resistance_ehc_indoor_roof = 0.10D0
   END TYPE SUEWS_CONFIG
   TYPE, PUBLIC :: OTHER_CONFIG
      INTEGER :: OtherMethod = 0
   END TYPE OTHER_CONFIG
END MODULE module_ctrl_type
"""

SELECTORS = frozenset({"stabilitymethod", "rsllevel"})

SOURCE = """\
MODULE module_phys_example
   USE module_ctrl_const_options, ONLY: STABILITY_CAMPBELL_NORMAN, RSL_LEVEL_NONE
   IMPLICIT NONE
CONTAINS
   SUBROUTINE example(config, StabilityMethod, RSLLevel, OtherMethod, x)
      IF (StabilityMethod == 3) x = 1
      IF (config%StabilityMethod /= 2 .AND. RSLLevel > 0) x = 2
      IF (1 .EQ. RSLLevel) x = 3
      x = MERGE(1, 2, RSLLevel == 2)
      IF (StabilityMethod == STABILITY_CAMPBELL_NORMAN) x = 4
      IF (RSLLevel > RSL_LEVEL_NONE) x = 5
      IF (OtherMethod == 1) x = 6
      IF (StabilityMethod == 3.0) x = 7
      CALL errorHint(1, 'StabilityMethod == 3 in a string', x, x, 1)
      SELECT CASE (StabilityMethod)
      CASE (2)
         SELECT CASE (OtherMethod)
         CASE (1, 2)
            x = 8
         END SELECT
      CASE (3:5)
         x = 9
      CASE (STABILITY_CAMPBELL_NORMAN)
         x = 10
      CASE DEFAULT
         x = 11
      END SELECT
   END SUBROUTINE example
END MODULE module_phys_example
"""

# StabilityMethod: `== 3`, `/= 2`, CASE (2) and CASE (3:5); RSLLevel: `> 0`,
# `1 .EQ.` and the MERGE mask.
EXPECTED = {"rsllevel": 3, "stabilitymethod": 5}


def _make_repo(tmp_path: Path, source: str, baseline: dict | None = None) -> Path:
    """Build a throwaway repo root with the type, one source file and a baseline."""
    src = tmp_path / "src" / "suews" / "src"
    src.mkdir(parents=True, exist_ok=True)
    (src / "suews_ctrl_type.f95").write_text(TYPE_SOURCE, encoding="utf-8")
    (src / "suews_phys_example.f95").write_text(source, encoding="utf-8")
    baseline_path = tmp_path / check_option_literals.BASELINE_PATH
    baseline_path.parent.mkdir(parents=True, exist_ok=True)
    if baseline is not None:
        payload = {"files": {"src/suews/src/suews_phys_example.f95": baseline}}
        baseline_path.write_text(json.dumps(payload), encoding="utf-8")
    return tmp_path


def _run(repo_root: Path, *flags: str) -> int:
    return check_option_literals.main([
        "check_fortran_option_literals",
        str(repo_root),
        *flags,
    ])


def test_selectors_are_the_integer_fields_of_suews_config():
    """Only INTEGER fields of SUEWS_CONFIG count; other types and kinds do not."""
    assert check_option_literals.selectors_from_type(TYPE_SOURCE) == SELECTORS


def test_selectors_cover_kind_and_multi_name_declarations():
    """A kind selector or several names on one line still declare selectors."""
    source = """\
   TYPE, PUBLIC :: SUEWS_CONFIG
      INTEGER(KIND=4) :: KindMethod = 0
      INTEGER :: FirstMethod = 0, SecondMethod ! a, b
      INTEGER, PARAMETER :: Unused = 1
   END TYPE SUEWS_CONFIG
"""
    assert check_option_literals.selectors_from_type(source) == {
        "kindmethod",
        "firstmethod",
        "secondmethod",
        "unused",
    }


def test_live_selectors_include_the_named_families():
    """The live type yields the selectors that wave 1 of gh#2325 named."""
    selectors = check_option_literals.selectors_from_type(
        (REPO_ROOT / check_option_literals.TYPE_PATH).read_text(encoding="utf-8")
    )
    assert {
        "emissionsmethod",
        "netradiationmethod",
        "stabilitymethod",
        "storageheatmethod",
        "rsllevel",
    } <= selectors


def test_counts_comparisons_and_skips_named_codes():
    """Bare integers count on either side, through components, in dotted form
    and in CASE lists of a SELECT on a selector; named constants, reals,
    strings and other variables do not."""
    counts = check_option_literals.count_option_literals(SOURCE, SELECTORS)

    assert counts == EXPECTED


@pytest.mark.parametrize(
    "source, expected",
    [
        ("IF (StabilityMethod == &\n   & 3) x = 1", {"stabilitymethod": 1}),
        ("IF (x > 1.AND.RSLLevel == 2) y = 1", {"rsllevel": 1}),
        ("IF (RSLLevel.GE.1_4) y = 1", {"rsllevel": 1}),
        ("IF (rsllevel == -1) y = 1", {"rsllevel": 1}),
        ("IF (RSLLevel2 == 1 .OR. xRSLLevel == 1) y = 1", {}),
        ("IF (MOD(StabilityMethod, 10) == 1) y = 1", {}),
        (
            "IF (StabilityMethod == 3) y = 1 ! StabilityMethod == 4",
            {"stabilitymethod": 1},
        ),
        (
            "SELECT CASE (config % StabilityMethod)\nCASE (2, 4)\nEND SELECT",
            {"stabilitymethod": 2},
        ),
        ("name: SELECT CASE (RSLLevel)\nCASE (1)\nEND SELECT name", {"rsllevel": 1}),
        ("SELECT TYPE (p)\nCASE (1)\nEND SELECT", {}),
    ],
)
def test_fortran_lexical_boundaries(source, expected):
    """Count across continuations, dotted operators and kind suffixes, and
    reject partial identifiers, function arguments and comments."""
    counts = check_option_literals.count_option_literals(source, SELECTORS)

    assert counts == expected


def test_matching_baseline_passes(tmp_path):
    repo = _make_repo(tmp_path, SOURCE, EXPECTED)

    assert _run(repo) == 0


def test_new_comparison_fails(tmp_path, capsys):
    """A count above the baseline fails and names the file and selector."""
    baseline = {**EXPECTED, "stabilitymethod": 4}
    repo = _make_repo(tmp_path, SOURCE, baseline)

    assert _run(repo) == 1
    report = capsys.readouterr().err
    assert "suews_phys_example.f95: stabilitymethod 4 -> 5" in report


def test_new_file_with_comparison_fails(tmp_path, capsys):
    """A file absent from the baseline is allowed zero bare comparisons."""
    repo = _make_repo(tmp_path, SOURCE, EXPECTED)
    extra = repo / "src" / "suews" / "src" / "suews_phys_new.f95"
    extra.write_text("IF (RSLLevel == 1) x = 1\n", encoding="utf-8")

    assert _run(repo) == 1
    assert "suews_phys_new.f95: rsllevel 0 -> 1" in capsys.readouterr().err


def test_stale_baseline_fails(tmp_path, capsys):
    """A count below the baseline fails until the baseline is lowered."""
    baseline = {**EXPECTED, "rsllevel": 4}
    repo = _make_repo(tmp_path, SOURCE, baseline)

    assert _run(repo) == 1
    assert "rsllevel 4 -> 3" in capsys.readouterr().err


def test_write_baseline_round_trips(tmp_path):
    """--write-baseline records the tree, after which the check passes."""
    repo = _make_repo(tmp_path, SOURCE)

    assert _run(repo, "--write-baseline") == 0
    payload = json.loads(
        (repo / check_option_literals.BASELINE_PATH).read_text(encoding="utf-8")
    )
    assert payload["files"] == {"src/suews/src/suews_phys_example.f95": EXPECTED}
    assert _run(repo) == 0


def test_source_tree_matches_baseline():
    """The committed baseline equals the shipped Fortran's counts."""
    assert _run(REPO_ROOT) == 0
