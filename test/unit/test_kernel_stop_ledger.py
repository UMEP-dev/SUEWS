"""Keep ``kernel_stop_ledger.yml`` in step with the stops in the source (#3002).

The model can stop a run in the Fortran kernel, in the C interface and in the
Rust bridge. The ledger states, for each stop, which validator rule refuses the
configuration first or why no configuration reaches it. These tests count the
stops in the source, so a new guard fails here until the ledger answers that
question for it. The ledger's header says what is not counted.
"""

from __future__ import annotations

from collections import defaultdict
from pathlib import Path
import re
from typing import Any

import pytest
import yaml

from supy.data_model.validation.catalogue import RulesRegistry

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID"),
]

ROOT = Path(__file__).resolve().parents[2]
LEDGER = Path(__file__).with_name("kernel_stop_ledger.yml")
FORTRAN_DIRS = ("src/suews/src", "src/suews/ext_lib", "src/suews_bridge/c_api")
ERROR_MODULE = "src/suews/src/suews_ctrl_error.f95"
BRIDGE = "src/suews_bridge/src/sim.rs"
# Parts of the SPARTACUS library that SUEWS does not compile: its command-line
# program and its file access.
NOT_COMPILED = {
    "src/suews/ext_lib/spartacus-surface/driver",
    "src/suews/ext_lib/spartacus-surface/utilities/easy_netcdf.F90",
}

# Checks that are not catalogue rules; the ledger's header explains them.
OTHER_CHECKS = {"data_model", "forcing_check", "restart_readiness"}
ANSWERS = {"refused_by", "not_reachable", "known_gap"}

# Routines that only raise one code: each call to them is a stop as well.
REPORTERS = {
    "fail_rsl_prms": 114,
    "invalid_stability_zl": 112,
    "radiation_abort": 111,
    "raise_pack_overflow": 104,
    "reject_netradiationmethod": 100,
}
# A continuation (``&``) may stand between any two words. ``tls_error_set`` is
# the name under which the SPARTACUS library calls the same error store.
_STOP_CALL = re.compile(
    r"\bCALL[\s&]+(set_supy_error|tls_error_set|ErrorHint)[\s&]*\([\s&]*(\w+)",
    re.IGNORECASE,
)
_REPORTER_CALL = re.compile(
    rf"(?:\bCALL\b|=)[\s&]*({'|'.join(REPORTERS)})\b", re.IGNORECASE
)
# A comment starts at the first ``!`` outside quotes.
_COMMENT = re.compile(r"""(?m)^((?:[^'"!\n]|'[^'\n]*'|"[^"\n]*")*)!.*$""")
_HINT_BRANCH = re.compile(
    r"IF \(errh == (\d+)\) THEN(.*?)(?=\n\s*(?:ELSEIF|END IF)\b)", re.DOTALL
)

Stops = dict[Any, list[str]]


def _fortran_code(path: Path) -> str:
    """Return the source without comments; line numbers stay the same."""
    text = path.read_text(encoding="utf-8", errors="replace")
    return _COMMENT.sub(r"\1", text)


def _place(path: Path, text: str, position: int) -> str:
    line = text.count("\n", 0, position) + 1
    return f"{path.relative_to(ROOT).as_posix()}:{line}"


def _warning_codes() -> set[int]:
    """Return the ``ErrorHint`` codes that let the run continue."""
    branches = _HINT_BRANCH.findall(_fortran_code(ROOT / ERROR_MODULE))
    return {
        int(code)
        for code, body in branches
        if "flag_continue_on_error = .TRUE." in body
    }


def _kernel_stops() -> Stops:
    """Return the places that raise each fatal code in Fortran."""
    warnings = _warning_codes()
    stops: Stops = defaultdict(list)
    for folder in FORTRAN_DIRS:
        for path in sorted((ROOT / folder).rglob("*")):
            relative = path.relative_to(ROOT)
            if path.suffix.lower() not in {".f95", ".f90"} or any(
                relative.is_relative_to(part) for part in NOT_COMPILED
            ):
                continue
            text = _fortran_code(path)
            for call in _STOP_CALL.finditer(text):
                name, argument = call.groups()
                code = re.match(r"\d+", argument)
                if code is None:
                    # ErrorHint passes the code of its own caller on.
                    assert (path, argument) == (ROOT / ERROR_MODULE, "errh"), (
                        f"{_place(path, text, call.start())}: write the error code "
                        "as a number, so that the ledger can count it"
                    )
                    continue
                value = int(code[0])
                if name.lower() == "errorhint" and value in warnings:
                    continue
                stops[value].append(_place(path, text, call.start()))
            for call in _REPORTER_CALL.finditer(text):
                value = REPORTERS[call[1].lower()]
                stops[value].append(_place(path, text, call.start()))
    return dict(stops)


def _bridge_stops() -> Stops:
    """Return the places that refuse a run, by function in ``sim.rs``."""
    path = ROOT / BRIDGE
    text = re.sub(r"(?m)^[ \t]*//.*$", "", path.read_text(encoding="utf-8"))
    text = re.split(r"#\[cfg\(test\)\]\s*mod ", text)[0]
    stops: Stops = defaultdict(list)
    function = ""
    pattern = r"\bfn (\w+)|\bsimulation_error\b|\bcode: -1\b"
    for match in re.finditer(pattern, text):
        if match[1]:
            function = match[1]
        elif function != "simulation_error":
            stops[function].append(_place(path, text, match.start()))
    return dict(stops)


def _ledger() -> dict[str, dict[Any, dict[str, Any]]]:
    return yaml.safe_load(LEDGER.read_text(encoding="utf-8"))


@pytest.mark.parametrize(
    ("section", "scan"), [("kernel", _kernel_stops), ("bridge", _bridge_stops)]
)
def test_every_stop_is_in_the_ledger(section, scan):
    """The ledger counts exactly the stops that the source holds."""
    # Arrange
    counted = {key: entry["stops"] for key, entry in _ledger()[section].items()}

    # Act
    found = scan()

    # Assert
    wrong = {
        key: {"ledger": counted.get(key, 0), "source": found.get(key, [])}
        for key in counted.keys() | found.keys()
        if counted.get(key, 0) != len(found.get(key, []))
    }
    assert not wrong, (
        f"stops differ from the '{section}' section of {LEDGER.name}; for each one, "
        f"state the rule that refuses it or why no configuration reaches it: {wrong}"
    )


def test_every_entry_answers_the_question():
    """Each entry names a check that exists, a reason or a known gap."""
    # Arrange
    checks = set(RulesRegistry().rules) | OTHER_CHECKS
    entries = [
        (key, entry) for section in _ledger().values() for key, entry in section.items()
    ]

    # Act
    unanswered = [key for key, entry in entries if not ANSWERS & entry.keys()]
    unknown_keys = {
        key: entry.keys() - ANSWERS - {"stops"}
        for key, entry in entries
        if entry.keys() - ANSWERS - {"stops"}
    }
    unknown_checks = {
        key: set(entry["refused_by"]) - checks
        for key, entry in entries
        if set(entry.get("refused_by", ())) - checks
    }

    # Assert
    assert not unanswered
    assert not unknown_keys
    assert not unknown_checks
