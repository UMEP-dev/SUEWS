"""``ohm_inc_qf`` is asked for only once the storage heat scheme is chosen (gh#3159).

The rule table changes one field at a time and reads the report alone; here what
the updated file is given counts as well.
"""

from __future__ import annotations

from pathlib import Path
from typing import Any

from edited_sample import sample_with
import pytest
import yaml

from supy.data_model.validation import validate_config
from supy.data_model.validation.pipeline.consistency_checks import (
    critical_physics_findings,
)

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID"),
]

STORAGE = "model.physics.storage_heat"
INC_QF = "model.physics.ohm_inc_qf"
NESTED = {"ohm": {"include_qf": False}}
NOT_WRITTEN = object()


def _run(edits: dict[str, Any], tmp_path: Path) -> tuple[set[str], dict[str, Any]]:
    """Return which switches are called missing, and the physics of the updated file."""
    source = tmp_path / "config.yml"
    source.write_text(yaml.safe_dump(sample_with(edits)), encoding="utf-8")
    report = validate_config(
        source,
        mode="public",
        forcing="off",
        science_fixes="suggest",
        write_outputs=True,
    )
    updated = yaml.safe_load(
        (tmp_path / "updated_config.yml").read_text(encoding="utf-8")
    )
    asked = {
        issue.yaml_path
        for issue in report.issues
        if issue.yaml_path in {STORAGE, INC_QF}
        and issue.code in {"field.missing", "field.needed_by_scheme"}
    }
    return asked, updated.get("model", {}).get("physics", {})


@pytest.mark.parametrize(
    ("edits", "missing", "storage_heat", "ohm_inc_qf"),
    [
        # The examples of the issue.
        pytest.param({STORAGE: NESTED}, set(), NESTED, NOT_WRITTEN, id="nested"),
        pytest.param({STORAGE: ...}, {STORAGE}, None, NOT_WRITTEN, id="left out"),
        pytest.param({STORAGE: "ohm"}, {INC_QF}, "ohm", None, id="flat"),
        pytest.param({STORAGE: None}, {STORAGE}, None, NOT_WRITTEN, id="null"),
        # Nothing is written into a block that the file does not have.
        pytest.param(
            {"model.physics": ...},
            {STORAGE},
            NOT_WRITTEN,
            NOT_WRITTEN,
            id="no physics block",
        ),
        pytest.param(
            {"model": ...}, {STORAGE}, NOT_WRITTEN, NOT_WRITTEN, id="no model block"
        ),
        pytest.param(
            {STORAGE: ..., "model.physics.storageheatmethod": 1},
            {STORAGE},
            None,
            NOT_WRITTEN,
            id="outdated name",
        ),
        pytest.param(
            {STORAGE: ..., "model.physics.storageheatmethod": 0, INC_QF: None},
            {STORAGE, INC_QF},
            None,
            None,
            id="outdated name, null ohm_inc_qf",
        ),
        # Written from the issue alone, by an agent that had not seen the code.
        pytest.param(
            {STORAGE: ..., INC_QF: None},
            {STORAGE, INC_QF},
            None,
            None,
            id="left out, null ohm_inc_qf",
        ),
        pytest.param(
            {STORAGE: ..., INC_QF: "exclude"},
            {STORAGE},
            None,
            "exclude",
            id="left out, ohm_inc_qf chosen",
        ),
        pytest.param(
            {STORAGE: None, INC_QF: None},
            {STORAGE, INC_QF},
            None,
            None,
            id="both null",
        ),
        pytest.param(
            {
                STORAGE: ...,
                "model.physics.net_radiation": ...,
                "model.physics.emissions": ...,
                "model.physics.stability": ...,
            },
            {STORAGE},
            None,
            NOT_WRITTEN,
            id="several left out",
        ),
        pytest.param(
            {STORAGE: "ohm", INC_QF: "exclude"},
            set(),
            "ohm",
            "exclude",
            id="flat, both chosen",
        ),
    ],
)
def test_ohm_inc_qf_waits_for_the_storage_heat_scheme(
    edits: dict[str, Any],
    missing: set[str],
    storage_heat: Any,
    ohm_inc_qf: Any,
    tmp_path: Path,
) -> None:
    asked, physics = _run(edits, tmp_path)

    assert asked == missing

    def written(name: str) -> Any:
        entry = physics.get(name, NOT_WRITTEN)
        return entry["value"] if isinstance(entry, dict) and "value" in entry else entry

    assert written("storage_heat") == storage_heat
    assert written("ohm_inc_qf") == ohm_inc_qf


def test_a_null_beside_a_nested_scheme_is_still_reported() -> None:
    report = validate_config(
        sample_with({STORAGE: NESTED, INC_QF: None}), mode="public", forcing="off"
    )

    assert INC_QF in [i.yaml_path for i in report.issues if i.severity == "ERROR"]


@pytest.mark.parametrize(
    ("scheme", "edits", "codes"),
    [
        # The examples of the issue.
        pytest.param("ohm", {}, ["field.needed_by_scheme"], id="ohm, left out"),
        pytest.param("ohm", {INC_QF: None}, ["field.needed_by_scheme"], id="ohm, null"),
        pytest.param(
            "dyohm_building", {}, ["field.needed_by_scheme"], id="dyohm, left out"
        ),
        pytest.param("ohm", {INC_QF: "exclude"}, [], id="ohm, exclude"),
        pytest.param("ehc", {}, [], id="ehc, left out"),
        # Written from the issue alone, by an agent that had not seen the code.
        pytest.param(
            "dyohm_building",
            {INC_QF: None},
            ["field.needed_by_scheme"],
            id="dyohm, null",
        ),
        pytest.param("dyohm_building", {INC_QF: "exclude"}, [], id="dyohm, exclude"),
        pytest.param(
            "ohm", {INC_QF: "exclud"}, ["scheme.unknown_name"], id="ohm, misspelt"
        ),
        pytest.param("ehc", {INC_QF: None}, [], id="ehc, null"),
    ],
)
def test_a_missing_ohm_inc_qf_is_not_also_a_clash(
    scheme: str, edits: dict[str, Any], codes: list[str]
) -> None:
    """A value that is not there cannot clash with the scheme (gh#3197)."""
    report = validate_config(
        sample_with({STORAGE: scheme, **edits}),
        mode="public",
        forcing="off",
        science_fixes="suggest",
    )

    errors = [i for i in report.issues if i.severity == "ERROR"]
    assert [i.code for i in errors if i.yaml_path == INC_QF] == codes


@pytest.mark.parametrize("ohm_inc_qf", [None, ...], ids=["null", "left out"])
def test_the_later_check_asks_the_same(ohm_inc_qf: Any) -> None:
    config = sample_with({STORAGE: ...})
    if ohm_inc_qf is None:
        config["model"]["physics"]["ohm_inc_qf"] = None

    paths = {path for path, *_ in critical_physics_findings(config)}
    assert STORAGE in paths
    assert (INC_QF in paths) == (ohm_inc_qf is None)


@pytest.mark.parametrize("model", [{"value": 3}, {"value": None}, None, [], "ohm"])
def test_a_malformed_model_block_does_not_stop_the_check(model: Any) -> None:
    report = validate_config(
        sample_with({"model": model}), mode="public", forcing="off"
    )

    assert report.has_errors
    assert "validator.internal_error" not in {i.code for i in report.issues}


def test_leaving_out_the_stebbs_options_does_not_stop_the_check() -> None:
    report = validate_config(
        sample_with({STORAGE: ..., "model.physics.stebbs": ...}),
        mode="public",
        forcing="off",
    )

    missing = {i.yaml_path for i in report.issues if i.code == "field.missing"}
    assert STORAGE in missing
    assert "validator.internal_error" not in {i.code for i in report.issues}
