"""Contract of the validator's single normalise stage.

``normalise_config`` is the one place the validator folds legacy spellings
and shapes. These tests pin what it promises: every legacy spelling of a key
the sample configuration uses normalises to the same mapping as the current
spelling, the input is never modified, and a second pass changes nothing.
"""

from __future__ import annotations

import copy
from importlib.resources import files
import json
from typing import Any

from click.testing import CliRunner
import pytest
import yaml

from supy.cmd.suews_cli import cli
from supy.data_model.validation import validate_config
from supy.data_model.validation.normalise import (
    normalise_config,
    prepare_validation_input,
    set_aside_spelling_clashes,
)
from supy.data_model.validation.pipeline.phase_a import (
    LEGACY_SOIL_SELECTORS,
    RENAMED_PARAMS,
)

pytestmark = [pytest.mark.unit, pytest.mark.cfg, pytest.mark.contract("C-VALID")]


def _sample() -> dict:
    text = (files("supy") / "sample_data" / "sample_config.yml").read_text(
        encoding="utf-8"
    )
    return yaml.safe_load(text)


def _legacy_sites(cfg: dict) -> list[tuple[tuple, str, str]]:
    """Return ``(parent path, current key, legacy key)`` for every legacy spelling.

    Walks the first element of each list, so each distinct position is
    visited once. Legacy observed-soil selectors are left out: the stage keeps
    them by design (see ``normalise_config``).
    """
    legacy_by_current: dict[str, list[str]] = {}
    for old, new in RENAMED_PARAMS.items():
        if old not in LEGACY_SOIL_SELECTORS:
            legacy_by_current.setdefault(new, []).append(old)

    found: list[tuple[tuple, str, str]] = []

    def walk(node, path: tuple) -> None:
        if isinstance(node, dict):
            for key, value in node.items():
                for old in legacy_by_current.get(key, ()):
                    if old not in node:
                        found.append((path, key, old))
                walk(value, (*path, key))
        elif isinstance(node, list) and node:
            walk(node[0], (*path, 0))

    walk(cfg, ())
    return found


def _parent(cfg: dict, path: tuple):
    node = cfg
    for step in path:
        node = node[step]
    return node


def test_every_legacy_spelling_normalises_like_the_current_one() -> None:
    sample = _sample()
    expected = normalise_config(sample, repair=True).data
    sites = _legacy_sites(sample)
    assert len(sites) > 100, "the sample should exercise most of the alias table"

    mismatches = []
    for path, current, legacy in sites:
        cfg = copy.deepcopy(sample)
        parent = _parent(cfg, path)
        parent[legacy] = parent.pop(current)
        result = normalise_config(cfg, repair=True)
        if result.data != expected or (legacy, current) not in result.replacements:
            mismatches.append(".".join(map(str, (*path, legacy))))
    assert not mismatches, f"{len(mismatches)} legacy spellings differ: {mismatches}"


def test_normalise_leaves_its_input_untouched() -> None:
    sample = _sample()
    physics = sample["model"]["physics"]
    physics["netradiationmethod"] = physics.pop("net_radiation")
    before = copy.deepcopy(sample)
    normalise_config(sample)
    normalise_config(sample, repair=True)
    assert sample == before


def test_normalise_is_idempotent() -> None:
    sample = _sample()
    physics = sample["model"]["physics"]
    physics["netradiationmethod"] = physics.pop("net_radiation")
    once = normalise_config(sample, repair=True)
    twice = normalise_config(once.data, repair=True)
    assert twice.data == once.data
    assert twice.replacements == ()


def test_non_mapping_input_passes_through() -> None:
    assert normalise_config(["not", "a", "mapping"]).data == ["not", "a", "mapping"]
    assert normalise_config(None).replacements == ()


def _sample_with_nested_and_flat_setpoint() -> dict:
    """The sample with a flat STEBBS ``setpoint`` beside its nested block."""
    cfg = _sample()
    physics = cfg["model"]["physics"]
    assert physics["stebbs"]["setpoint"] == "constant"
    physics["setpoint"] = "variable"
    return cfg


_AMBIGUOUS_STEBBS = "both nested 'stebbs' and flat STEBBS physics switches"


def test_nested_stebbs_beside_a_flat_switch_is_rejected() -> None:
    cfg = _sample_with_nested_and_flat_setpoint()
    with pytest.raises(ValueError, match=_AMBIGUOUS_STEBBS):
        normalise_config(cfg)

    # The structural check repairs it: the nested value is kept and the flat
    # one dropped, as if it had never been given.
    repaired = normalise_config(cfg, repair=True).data
    assert repaired == normalise_config(_sample(), repair=True).data


@pytest.mark.parametrize("pipeline", ["B", "BC"])
def test_scientific_check_reports_ambiguous_stebbs(pipeline: str) -> None:
    report = validate_config(
        _sample_with_nested_and_flat_setpoint(), pipeline=pipeline, mode="dev"
    )
    errors = [i for i in report.issues if str(i.severity).lower().endswith("error")]
    assert report.verdict == "cannot_run"
    # The ambiguity is a spelling clash: reported once, at the entry, and the
    # later checks read the nested form the error says to keep (gh#2671).
    assert [i.code for i in errors] == ["A.PIPELINE.NORMALISATION_ERROR"]
    assert all(_AMBIGUOUS_STEBBS in i.message for i in errors)


@pytest.mark.parametrize("args", [["-p", "B"], ["-p", "BC"], ["--dry-run"]])
def test_command_reports_ambiguous_stebbs(tmp_path, args: list[str]) -> None:
    path = tmp_path / "config.yml"
    path.write_text(
        yaml.safe_dump(_sample_with_nested_and_flat_setpoint()), encoding="utf-8"
    )
    result = CliRunner().invoke(
        cli, ["validate", str(path), *args, "--mode", "dev", "--format", "json"]
    )
    assert result.exit_code == 1, result.output
    envelope = json.loads(result.stdout)
    assert any(_AMBIGUOUS_STEBBS in str(e.get("message")) for e in envelope["errors"])


def _sample_with_malformed_nested_stebbs() -> dict:
    """The sample with a null ``stebbs.enabled`` and a stray legacy ``value``."""
    cfg = _sample()
    stebbs = cfg["model"]["physics"]["stebbs"]
    stebbs["enabled"] = None
    stebbs["value"] = 0
    return cfg


def test_only_the_structural_check_repairs_legacy_shapes() -> None:
    cfg = _sample_with_malformed_nested_stebbs()

    as_given = normalise_config(cfg).data["model"]["physics"]["stebbs"]
    assert as_given["enabled"] is None
    assert as_given["value"] == 0

    repaired = normalise_config(cfg, repair=True).data["model"]["physics"]["stebbs"]
    assert "value" not in repaired


def test_model_check_after_the_scientific_check_sees_the_block_as_given() -> None:
    """BC hands the scientific check's input to the model check unrepaired."""
    report = validate_config(
        _sample_with_malformed_nested_stebbs(),
        pipeline="BC",
        mode="dev",
        continue_on_error=True,
    )
    codes = {i.code for i in report.issues if i.phase == "C"}
    assert "C.PYDANTIC.EXTRA_FORBIDDEN" in codes
    assert report.verdict not in {"config_runnable", "run_ready"}


def _codes_and_messages(report) -> list[tuple[str, str]]:
    return [
        (i.code, i.message)
        for i in report.issues
        if str(i.severity).lower().endswith("error")
    ]


def _with_snow_clash(cfg: dict) -> dict:
    physics = cfg["model"]["physics"]
    physics["snow_use"] = copy.deepcopy(physics["snow"])
    return cfg


def _with_deprecated_clash(cfg: dict) -> dict:
    physics = cfg["model"]["physics"]
    physics["netradiationmethod"] = copy.deepcopy(physics["net_radiation"])
    return cfg


def _with_stebbs_alias_clash(cfg: dict) -> dict:
    stebbs = cfg["model"]["physics"]["stebbs"]
    stebbs["parameters"] = {"value": 1}
    return cfg


def _with_three_snow_spellings(cfg: dict) -> dict:
    physics = cfg["model"]["physics"]
    physics["snowuse"] = copy.deepcopy(physics["snow"])
    physics["snow_use"] = copy.deepcopy(physics["snow"])
    return cfg


def _with_flat_ohm_beside_nested(cfg: dict) -> dict:
    cfg["model"]["physics"]["ohm_inc_qf"] = {"value": 0}
    return cfg


def _with_flat_kdown_beside_nested(cfg: dict) -> dict:
    cfg["model"]["physics"]["sw_dn_direct_frac"] = {"value": 0.5}
    return cfg


@pytest.mark.parametrize(
    ("make", "path", "kept", "set_aside"),
    [
        (_with_snow_clash, "model.physics", "snow", ("snow_use",)),
        (
            _with_deprecated_clash,
            "model.physics",
            "net_radiation",
            ("netradiationmethod",),
        ),
        (
            _with_stebbs_alias_clash,
            "model.physics.stebbs",
            None,
            ("parameter_source", "parameters"),
        ),
        (
            lambda cfg: _sample_with_nested_and_flat_setpoint(),
            "model.physics",
            "stebbs",
            ("setpoint",),
        ),
        (
            _with_three_snow_spellings,
            "model.physics",
            "snow",
            ("snowuse", "snow_use"),
        ),
        (
            _with_flat_ohm_beside_nested,
            "model.physics",
            "storage_heat.ohm.include_qf",
            ("ohm_inc_qf",),
        ),
        (
            _with_flat_kdown_beside_nested,
            "model.physics",
            "kdown_split_method.constant.sw_dn_direct_frac",
            ("sw_dn_direct_frac",),
        ),
    ],
    ids=[
        "public-alias",
        "deprecated",
        "stebbs-alias",
        "nested-and-flat",
        "three-spellings",
        "flat-ohm",
        "flat-kdown",
    ],
)
def test_a_spelling_clash_keeps_the_spelling_the_error_advises(
    make, path: str, kept: str | None, set_aside: tuple[str, ...]
) -> None:
    """Each kind of clash is set aside the way its error tells the user to fix it."""
    cfg = make(_sample())
    before = copy.deepcopy(cfg)

    resolution = set_aside_spelling_clashes(cfg)

    assert cfg == before
    assert [(c.path, c.kept, c.set_aside) for c in resolution.clashes] == [
        (path, kept, set_aside)
    ]
    message = resolution.clashes[0].message
    assert (
        f"Use only '{kept}'" in message
        or "Use only the nested" in message
        or (kept is None and "Use only one spelling" in message)
    )
    for name in set_aside:
        assert name not in _at(resolution.data, path)
    # The copy normalises cleanly in both modes, as an unclashed one does.
    normalise_config(resolution.data)
    normalise_config(resolution.data, repair=True)


def _with_two_legacy_spellings(cfg: dict, second: Any) -> dict:
    stebbs = cfg["model"]["physics"]["stebbs"]
    stebbs["outer_cap_fraction"] = stebbs.pop("capacitance")
    stebbs["rcmethod"] = second
    return cfg


def _at(data: dict, dotted: str) -> dict:
    for key in dotted.split("."):
        data = data[key]
    return data


def test_two_legacy_spellings_with_no_current_one_are_both_set_aside() -> None:
    """With no spelling to keep, every spelling given is set aside and reported."""
    cfg = _sample()
    stebbs = cfg["model"]["physics"]["stebbs"]
    cfg = _with_two_legacy_spellings(cfg, copy.deepcopy(stebbs["capacitance"]))

    resolution = set_aside_spelling_clashes(cfg)

    assert [(c.path, c.kept, c.set_aside) for c in resolution.clashes] == [
        ("model.physics.stebbs", None, ("outer_cap_fraction", "rcmethod"))
    ]
    left = resolution.data["model"]["physics"]["stebbs"]
    assert not {"outer_cap_fraction", "rcmethod", "capacitance"} & set(left)
    assert "with none of them where it names none" in resolution.notice()


def test_two_legacy_spellings_with_different_values_fail_validation_once() -> None:
    """The public validator reports the legacy pair once and never picks a value."""
    cfg = _sample()
    stebbs = cfg["model"]["physics"]["stebbs"]
    given = copy.deepcopy(stebbs["capacitance"])
    other = {**given, "value": 2} if isinstance(given, dict) else 2
    assert other != given

    report = validate_config(_with_two_legacy_spellings(cfg, other), mode="dev")

    errors = _codes_and_messages(report)
    assert [code for code, _ in errors] == ["A.PIPELINE.NORMALISATION_ERROR"]
    assert "'outer_cap_fraction'" in errors[0][1]
    assert "'rcmethod'" in errors[0][1]
    assert report.verdict not in {"config_runnable", "run_ready"}


def test_the_entry_builds_each_view_once_from_one_read() -> None:
    """The entry sets the clash aside before building both views."""
    prepared = prepare_validation_input(_with_snow_clash(_sample()))

    assert [c.kept for c in prepared.spelling.clashes] == ["snow"]
    assert prepared.plain_error is None and prepared.structural_error is None
    assert prepared.plain == normalise_config(_sample()).data
    assert prepared.structural.data == normalise_config(_sample(), repair=True).data
    assert "snow_use" in prepared.raw["model"]["physics"]


@pytest.mark.parametrize(
    "make", [_with_snow_clash, _with_deprecated_clash, _with_stebbs_alias_clash]
)
def test_a_spelling_clash_is_reported_once_with_one_notice(make) -> None:
    """Collecting every issue, the clash is one error, and one warning says why."""
    report = validate_config(make(_sample()), mode="dev")

    errors = _codes_and_messages(report)
    assert [code for code, _ in errors] == ["A.PIPELINE.NORMALISATION_ERROR"]
    notices = [
        i for i in report.issues if i.code == "VALIDATOR.SPELLING_CLASH_SET_ASIDE"
    ]
    assert len(notices) == 1
    assert "left out" in notices[0].message
