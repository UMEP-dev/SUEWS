"""Engine-contract checks are reported beside other model errors (#2670).

With any other model error present, each engine-contract check whose inputs
are valid still runs and reports under its own ``rule_id``, and each whose
inputs are invalid is reported as skipped, naming the invalid field. Both
are checked here on the four validation routes. The engine handoff itself
(``SUEWSConfig.validate_for_engine``) keeps stopping at its first failure and
re-validating the configuration before a run.
"""

from __future__ import annotations

from collections.abc import Callable
import copy
from functools import lru_cache
from importlib.resources import files
import json
from typing import Any, NamedTuple

from click.testing import CliRunner
import pytest
import yaml

from supy.cmd.suews_cli import cli
from supy.data_model.core import SUEWSConfig
from supy.data_model.validation import validate_config

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID"),
]

_SAMPLE_DIR = files("supy") / "sample_data"
_FORCING_NAME = "Kc_2012_data_60.txt"
ROUTES = ("library", "command", "dry_run", "dry_run_apply")

Mutation = Callable[[dict[str, Any]], None]


@lru_cache(maxsize=1)
def _sample() -> dict[str, Any]:
    return yaml.safe_load(
        (_SAMPLE_DIR / "sample_config.yml").read_text(encoding="utf-8")
    )


def _props(cfg: dict[str, Any]) -> dict[str, Any]:
    return cfg["sites"][0]["properties"]


def _paved(cfg: dict[str, Any]) -> dict[str, Any]:
    return _props(cfg)["land_cover"]["paved"]


# Faults independent of the engine contract: one makes the model refuse a
# scheme name, the other a surface-fraction sum.
def _unknown_scheme(cfg: dict[str, Any]) -> None:
    cfg["model"]["physics"]["net_radiation"] = {"value": "not_a_scheme"}


def _fraction_sum(cfg: dict[str, Any]) -> None:
    _paved(cfg)["sfr"] = {"value": 0.53}


# Engine-contract faults, each found only at the engine handoff on its own.
def _missing_drainage(cfg: dict[str, Any]) -> None:
    _paved(cfg).pop("storage_drain_params")


def _null_daywat(cfg: dict[str, Any]) -> None:
    _props(cfg)["irrigation"]["daywat"]["monday"] = None


# Invalid values on a field an engine-contract check reads.
def _invalid_paved_sfr(cfg: dict[str, Any]) -> None:
    _paved(cfg)["sfr"] = {"value": "not_a_number"}


def _invalid_daywat(cfg: dict[str, Any]) -> None:
    _props(cfg)["irrigation"]["daywat"]["monday"] = "not_a_number"


def _invalid_soil_depth(cfg: dict[str, Any]) -> None:
    _paved(cfg)["soil_depth"] = {"value": "not_a_number"}


_DRAINAGE_FINDING = (
    "sites[0].properties.land_cover.paved.storage_drain_params: "
    "Missing drainage block for an active non-water surface"
)
_DAYWAT_FINDING = "irrigation.daywat.monday is null but modelled water use reads it"


class Entry(NamedTuple):
    """One reported issue: its severity, rule, message, path, and blocked rules."""

    severity: str
    rule_id: str
    message: str
    yaml_path: str = ""
    blocked_rules: tuple[str, ...] = ()
    also_reported_by: tuple[str, ...] = ()


def _write(tmp_path, mutations: tuple[Mutation, ...]):
    cfg = copy.deepcopy(_sample())
    for mutate in mutations:
        mutate(cfg)
    cfg["model"]["control"].update(start_time="2012-01-01", end_time="2012-01-02")
    with (_SAMPLE_DIR / _FORCING_NAME).open(encoding="utf-8") as stream:
        lines = "".join(stream.readline() for _ in range(49))
    (tmp_path / _FORCING_NAME).write_text(lines, encoding="utf-8")
    path = tmp_path / "config.yml"
    path.write_text(yaml.safe_dump(cfg, sort_keys=False), encoding="utf-8")
    return path


def _issue_entries(issues) -> list[Entry]:
    return [
        Entry(
            str(issue.get("severity") or "").upper(),
            str(issue.get("rule_id") or ""),
            str(issue.get("message") or ""),
            str(issue.get("yaml_path") or ""),
            tuple(issue.get("blocked_rules") or ()),
            tuple(issue.get("also_reported_by") or ()),
        )
        for issue in issues
        if isinstance(issue, dict)
    ]


def _run(route: str, path) -> tuple[bool, list[Entry]]:
    """Validate *path* on *route*, collecting every issue (the default)."""
    if route == "library":
        report = validate_config(path, forcing="on")
        return report.is_config_runnable, [
            Entry(
                issue.severity,
                issue.rule_id or "",
                issue.message,
                issue.yaml_path or "",
                tuple(issue.blocked_rules),
                tuple(issue.also_reported_by),
            )
            for issue in report.issues
        ]
    args = ["validate", str(path), "--forcing", "on", "--format", "json"]
    if route == "dry_run":
        args.append("--dry-run")
    elif route == "dry_run_apply":
        args += ["--dry-run", "--science-fixes", "apply"]
    result = CliRunner().invoke(cli, args)
    if result.exception is not None and not isinstance(result.exception, SystemExit):
        raise result.exception
    assert result.exit_code in {0, 1}, result.output
    out = json.loads(result.stdout)
    if route == "command":
        # The published run lists its findings in the report it wrote.
        entries = _issue_entries(out["data"]["validation_report"]["findings"])
    else:
        entries = _issue_entries(out["data"]["files"][0]["findings"])
    return result.exit_code == 0, entries


def _reported(entries: list[Entry], text: str) -> bool:
    return any(e.severity == "ERROR" and text in e.message for e in entries)


def _rule_evaluations(route: str, path) -> list[dict[str, Any]]:
    """Return ``rule_evaluations`` across library, full CLI, and dry-run routes (gh#2874)."""
    if route == "library":
        return list(validate_config(path, forcing="on").rule_evaluations)
    args = ["validate", str(path), "--forcing", "on", "--format", "json"]
    if route == "dry_run":
        args.append("--dry-run")
    elif route == "dry_run_apply":
        args += ["--dry-run", "--science-fixes", "apply"]
    result = CliRunner().invoke(cli, args)
    assert result.exit_code in {0, 1}, result.output
    out = json.loads(result.stdout)
    if route == "command":
        top_evals = list(out["data"]["rule_evaluations"])
        assert top_evals == list(out["data"]["validation_report"]["rule_evaluations"])
        return top_evals
    return list(out["data"]["files"][0]["rule_evaluations"])


def _skip_notices(entries: list[Entry], rule_id: str) -> list[str]:
    """Return paths of blocking error findings that list *rule_id* in ``blocked_rules``."""
    return [
        e.yaml_path
        for e in entries
        if e.severity == "ERROR" and rule_id in e.blocked_rules
    ]


# ---------------------------------------------------------------------------
# Engine-contract checks with valid inputs run and report
# ---------------------------------------------------------------------------

_BOTH_REPORTED = {
    "unknown_scheme+missing_drainage": (
        (_unknown_scheme, _missing_drainage),
        ("'net_radiation' got unknown scheme name", _DRAINAGE_FINDING),
    ),
    "fraction_sum+missing_drainage": (
        (_fraction_sum, _missing_drainage),
        ("Surface fractions sum to 1.1000", _DRAINAGE_FINDING),
    ),
    "unknown_scheme+null_daywat": (
        (_unknown_scheme, _null_daywat),
        ("'net_radiation' got unknown scheme name", _DAYWAT_FINDING),
    ),
    "fraction_sum+null_daywat": (
        (_fraction_sum, _null_daywat),
        ("Surface fractions sum to 1.1000", _DAYWAT_FINDING),
    ),
}


@pytest.mark.parametrize("route", ROUTES)
@pytest.mark.parametrize("case", list(_BOTH_REPORTED))
def test_both_faults_are_reported(tmp_path, route: str, case: str) -> None:
    """An engine-contract finding is reported beside an independent error."""
    mutations, findings = _BOTH_REPORTED[case]
    passed, entries = _run(route, _write(tmp_path, mutations))
    assert not passed
    for finding in findings:
        assert _reported(entries, finding), (finding, entries)


@pytest.mark.parametrize("route", ROUTES)
def test_engine_contract_finding_is_reported_once(tmp_path, route: str) -> None:
    """A finding the model check already lists is not repeated."""
    _, entries = _run(route, _write(tmp_path, (_fraction_sum, _null_daywat)))
    assert sum(_DAYWAT_FINDING in e.message for e in entries) == 1, entries


# ---------------------------------------------------------------------------
# Engine-contract checks reading an invalid field are reported as skipped
# ---------------------------------------------------------------------------

_HELD_BACK = {
    "invalid_sfr+missing_drainage": (
        (_invalid_paved_sfr, _missing_drainage),
        "sites[0].properties.land_cover.paved.sfr",
        ("drainage_blocks_present",),
        _DRAINAGE_FINDING,
    ),
    "unknown_scheme+invalid_daywat": (
        (_unknown_scheme, _invalid_daywat),
        "sites[0].properties.irrigation.daywat.monday",
        ("active_scheme_nulls",),
        _DAYWAT_FINDING,
    ),
    # A main-pass check of an engine-contract step that read an invalid field.
    "unknown_scheme+invalid_soil_depth": (
        (_unknown_scheme, _invalid_soil_depth),
        "sites[0].properties.land_cover.paved.soil_depth",
        ("soil_depth_capacity",),
        None,
    ),
}


@pytest.mark.parametrize("route", ROUTES)
@pytest.mark.parametrize("case", list(_HELD_BACK))
def test_check_reading_an_invalid_field_is_skipped(
    tmp_path, route: str, case: str
) -> None:
    """The skip notice names the invalid field; no default replaces it."""
    mutations, path, rule_ids, held_finding = _HELD_BACK[case]
    passed, entries = _run(route, _write(tmp_path, mutations))
    assert not passed
    for rule_id in rule_ids:
        notices = _skip_notices(entries, rule_id)
        assert path in notices, (rule_id, path, notices)
    if held_finding is not None:
        assert not _reported(entries, held_finding)


# ---------------------------------------------------------------------------
# Field-path matching
# ---------------------------------------------------------------------------


@pytest.mark.parametrize(
    ("loc", "expected"),
    [
        (
            (
                "sites",
                0,
                "properties",
                "land_cover",
                "paved",
                "sfr",
                "RefValue[float]",
                "value",
            ),
            "sites[0].properties.land_cover.paved.sfr",
        ),
        (
            ("sites", 0, "properties", "land_cover", "paved", "sfr", "float"),
            "sites[0].properties.land_cover.paved.sfr",
        ),
        (("model", "control", "tstep", "RefValue[int]"), "model.control.tstep"),
        (
            ("sites", 1, "properties", "irrigation", "daywat", "monday"),
            "sites[1].properties.irrigation.daywat.monday",
        ),
        ((), None),
    ],
)
def test_field_path_from_pydantic_location(loc, expected) -> None:
    from supy.data_model.validation.engine_contract import (  # ruff: ignore[import-outside-top-level]
        field_path_from_loc,
    )

    assert field_path_from_loc(loc) == expected


@pytest.mark.parametrize(
    ("reads", "invalid", "expected"),
    [
        # Wildcards match any site and any surface.
        (
            ("sites.*.properties.land_cover.*.sfr",),
            ("sites[0].properties.land_cover.paved.sfr",),
            ("sites[0].properties.land_cover.paved.sfr",),
        ),
        # A read of a whole block depends on every field inside it.
        (
            ("sites.*.properties.irrigation",),
            ("sites[2].properties.irrigation.daywat.monday",),
            ("sites[2].properties.irrigation.daywat.monday",),
        ),
        # An invalid block invalidates every field read inside it.
        (
            ("sites.*.properties.land_cover.*.sfr",),
            ("sites[0].properties.land_cover",),
            ("sites[0].properties.land_cover",),
        ),
        # Concrete indices are compared as given.
        (
            ("sites[1].properties.land_cover.paved.sfr",),
            ("sites[0].properties.land_cover.paved.sfr",),
            (),
        ),
        # A sibling field is not a dependency.
        (
            ("sites.*.properties.land_cover.*.sfr",),
            ("sites[0].properties.land_cover.paved.alb",),
            (),
        ),
    ],
)
def test_blocking_field_paths(reads, invalid, expected) -> None:
    from supy.data_model.validation.catalogue.rules_core import (  # ruff: ignore[import-outside-top-level]
        blocking_field_paths,
    )

    assert blocking_field_paths(reads, invalid) == expected


def test_normalise_field_path_brackets_and_dots_agree() -> None:
    from supy.data_model.validation.catalogue.rules_core import (  # ruff: ignore[import-outside-top-level]
        normalise_field_path,
    )

    assert normalise_field_path("sites[0].properties.sfr") == normalise_field_path(
        "sites.0.properties.sfr"
    )


# ---------------------------------------------------------------------------
# The engine handoff is unchanged
# ---------------------------------------------------------------------------


def test_validate_for_engine_still_stops_at_first_failure() -> None:
    """``validate_for_engine`` stops at the fraction sum, before drainage."""
    cfg = copy.deepcopy(_sample())
    _fraction_sum(cfg)
    _missing_drainage(cfg)
    config = SUEWSConfig.from_dict(cfg)
    with pytest.raises(ValueError) as exc:
        config.validate_for_engine()
    assert "Surface fractions sum to 1.1000" in str(exc.value)
    assert "Missing drainage block" not in str(exc.value)


def test_validate_for_engine_revalidates_a_changed_configuration() -> None:
    """A value changed in place after loading is refused at the handoff."""
    config = SUEWSConfig.from_dict(copy.deepcopy(_sample()))
    config.validate_for_engine()
    alb = config.sites[0].properties.land_cover.paved.alb
    alb.value = 5.0
    with pytest.raises(ValueError, match="less than or equal to 1"):
        config.validate_for_engine()


@pytest.mark.parametrize("route", ROUTES)
@pytest.mark.parametrize(
    "case",
    ["second", "water", "bldgs", "bad-key", "timezone", "omitted", "empty", "ref"],
)
def test_r2_independent_drainage(tmp_path, route, case):
    def mutate(cfg):
        props = _props(cfg)
        land = props["land_cover"]
        _missing_drainage(cfg)
        if case == "second":
            other = copy.deepcopy(cfg["sites"][0])
            other.update(gridiv=2, name="Second")
            cfg["sites"].append(other)
            _invalid_paved_sfr(cfg)
        elif case in {"water", "bldgs"}:
            land[case]["sfr"] = {"value": "bad"}
        elif case in {"bad-key", "timezone"}:
            props[case] = 999
        else:
            _unknown_scheme(cfg)
            land.pop("paved")
            if case != "omitted":
                land["paved"] = {} if case == "empty" else {"ref": None}

    passed, entries = _run(route, _write(tmp_path, (mutate,)))
    assert not passed
    expected = (
        _DRAINAGE_FINDING.replace("[0]", "[1]")
        if case == "second"
        else _DRAINAGE_FINDING
    )
    assert _reported(entries, expected), entries
    skips = _skip_notices(entries, "drainage_blocks_present")
    if case in {"second", "bldgs"}:
        surface = "paved" if case == "second" else case
        assert f"sites[0].properties.land_cover.{surface}.sfr" in "".join(skips)
    else:
        assert not skips


@pytest.mark.parametrize("route", ROUTES)
@pytest.mark.parametrize("flag", ["1", 1, "bad_emissions", 999])
def test_r2_scheme_branches(tmp_path, route, flag):
    def mutate(cfg):
        _unknown_scheme(cfg)
        if flag == "bad_emissions":
            cfg["model"]["physics"]["emissions"] = {"value": "bad"}
            _null_daywat(cfg)
        else:
            irrigation = _props(cfg)["irrigation"]
            irrigation["daywat"]["monday"] = flag
            irrigation["daywatper"]["monday"] = None

    passed, entries = _run(route, _write(tmp_path, (mutate,)))
    assert not passed
    skips = "".join(_skip_notices(entries, "active_scheme_nulls"))
    if flag == "bad_emissions":
        assert _reported(entries, _DAYWAT_FINDING), entries
        assert "model.physics.emissions" in skips
    elif flag == 999:
        path = "sites[0].properties.irrigation.daywat"
        assert path in skips, entries
        assert path in "".join(_skip_notices(entries, "irrigation"))
    else:
        assert _reported(entries, "irrigation.daywatper.monday is null"), entries


@pytest.mark.parametrize("route", ROUTES)
@pytest.mark.parametrize(
    ("key", "rule"),
    [
        ("tstep", "output_frequency_timestep"),
        ("freq", "output_frequency_timestep"),
        ("alb_min", "vegetation_albedo_range"),
        ("porosity_min_deciduous", "deciduous_porosity_range"),
        ("sfr", "soil_depth_capacity"),
    ],
)
def test_r2_mirror_skips(tmp_path, route, key, rule):
    def mutate(cfg):
        _unknown_scheme(cfg)
        control = cfg["model"]["control"]
        if key == "tstep":
            control[key] = "bad"
        elif key == "freq":
            control["output"][key] = "bad"
        elif key == "sfr":
            _paved(cfg).update(sfr=1.2, soil_depth=0, soil_store_capacity=10)
        else:
            _props(cfg)["land_cover"]["dectr"][key] = None

    path = _write(tmp_path, (mutate,))
    passed, entries = _run(route, path)
    assert not passed
    prefix = {
        "freq": "model.control.output",
        "tstep": "model.control",
        "sfr": "sites[0].properties.land_cover.paved",
    }.get(key, "sites[0].properties.land_cover.dectr")
    field = f"{prefix}.{key}"
    assert field in "".join(_skip_notices(entries, rule)), entries
    if route == "library":
        report = validate_config(path, forcing="on")
        (record,) = [r for r in report.rule_evaluations if r["rule_id"] == rule]
        assert record["issue_count"] == 0 and not record["blocks"]
        assert not any(i.rule_id == rule for i in report.errors)
        assert record["status"] == "blocked" and field in record["blocked_by"]


def test_r2_live_config():
    data = copy.deepcopy(_sample())
    _missing_drainage(data)
    config = SUEWSConfig.from_dict(data)
    states = config.sites[0].initial_states
    states.evetr = states.evetr.model_copy(update={"sdd_id": None})
    report = validate_config(config, forcing="off")
    assert not report.is_config_runnable
    assert any("sdd_id" in issue.message for issue in report.errors)
    assert any(_DRAINAGE_FINDING in issue.message for issue in report.errors), (
        report.to_text()
    )
    assert states.evetr.sdd_id is None


def test_r2_deduplicated_records(tmp_path):
    path = _write(tmp_path, (_missing_drainage,))
    (tmp_path / _FORCING_NAME).unlink()
    report = validate_config(path, forcing="on")
    assert sum(_DRAINAGE_FINDING in i.message for i in report.errors) == 1
    rule = "drainage_blocks_present"
    (record,) = [r for r in report.rule_evaluations if r["rule_id"] == rule]
    assert record["issue_count"] == sum(i.rule_id == rule for i in report.issues)
    assert record["blocks"] and record.get("verdict") == "needs_input"
    (model,) = [r for r in report.rule_evaluations if r["rule_id"] == "pydantic_model"]
    assert not model["blocks"] and model["issue_count"] == sum(
        i.rule_id == "pydantic_model" for i in report.issues
    )


def test_r2_mirror_keeps_other_sites(tmp_path):
    def mutate(cfg):
        other = copy.deepcopy(cfg["sites"][0])
        other.update(gridiv=2, name="Second")
        cfg["sites"].append(other)
        for site in cfg["sites"]:
            site["properties"]["land_cover"]["paved"].update(
                soil_depth=0, soil_store_capacity=10
            )
        _paved(cfg)["sfr"] = 1.2

    report = validate_config(_write(tmp_path, (mutate,)), forcing="on")
    rule = "soil_depth_capacity"
    errors = [issue for issue in report.errors if issue.rule_id == rule]
    assert len(errors) == 1 and "Second" in errors[0].message
    (record,) = [r for r in report.rule_evaluations if r["rule_id"] == rule]
    assert record["status"] == "blocked" and record["blocks"]
    assert record["reason"] == "invalid_input"
    assert record["issue_count"] == 1
    assert any("sfr" in p for p in record.get("blocked_by", ()))
    assert not any(
        issue.code == "validator.rule_skipped" for issue in report.issues
    )


@pytest.mark.parametrize("route", ROUTES)
@pytest.mark.parametrize("freq", [301, "bad"])
def test_r3_bad_bound(tmp_path, route, freq):
    path = _write(tmp_path, (_unknown_scheme,))
    cfg = yaml.safe_load(path.read_text(encoding="utf-8"))
    control = cfg["model"]["control"]
    control.update(start_time="bad", tstep=300)
    control["output"]["freq"] = freq
    path.write_text(yaml.safe_dump(cfg, sort_keys=False), encoding="utf-8")
    passed, entries = _run(route, path)
    assert not passed
    if freq == 301:
        assert _reported(entries, "Output frequency (301s)"), entries
    else:
        assert "model.control.output.freq" in "".join(
            _skip_notices(entries, "output_frequency_timestep")
        )
    assert _reported(entries, "start_time")


def _second_site(cfg):
    other = copy.deepcopy(cfg["sites"][0])
    other.update(gridiv=2, name="Second")
    cfg["sites"].append(other)
    return other["properties"]


@pytest.mark.parametrize("route", ROUTES)
def test_r3_parent_abort(tmp_path, route):
    def mutate(cfg):
        _missing_drainage(cfg)
        _second_site(cfg)
        _props(cfg)["timezone"] = 999
        _paved(cfg)["sfr"] = 1.2
        _props(cfg)["land_cover"]["bldgs"].pop("storage_drain_params")

    passed, entries = _run(route, _write(tmp_path, (mutate,)))
    assert not passed
    skips = _skip_notices(entries, "drainage_blocks_present")
    assert "sites[0].properties.land_cover.paved.sfr" in "".join(skips)
    assert not _reported(entries, _DRAINAGE_FINDING)
    assert _reported(entries, _DRAINAGE_FINDING.replace("[0]", "[1]"))
    assert _reported(entries, _DRAINAGE_FINDING.replace("paved", "bldgs"))


@pytest.mark.parametrize("route", ROUTES)
def test_r3_dyohm(tmp_path, route):
    def mutate(cfg):
        cfg["model"]["physics"]["storage_heat"] = 6
        _second_site(cfg)["lambda_c"] = 0
        _props(cfg)["lambda_c"] = -1

    passed, entries = _run(route, _write(tmp_path, (mutate,)))
    assert not passed
    skips = _skip_notices(entries, "dyohm_storage_inputs")
    assert "sites.0.properties.lambda_c" in "".join(skips).replace("[0]", ".0")
    findings = [
        e.message for e in entries if "must be greater than 0 when DyOHM" in e.message
    ]
    assert len(findings) == 1 and "Second" in findings[0], entries


@pytest.mark.parametrize("route", ROUTES)
def test_r4_ohm_seasonal(tmp_path, route):
    def mutate(cfg):
        cfg["model"]["physics"].update(storage_heat=1, ohm_inc_qf=0)
        _props(cfg)["land_cover"]["grass"].update(
            soil_store_capacity="bad", ohm_threshold_summer_winter=None
        )

    passed, entries = _run(route, _write(tmp_path, (mutate,)))
    assert not passed
    assert "grass.soil_store_capacity" in "".join(
        _skip_notices(entries, "active_scheme_nulls")
    )
    assert any(
        e.severity == "ERROR"
        and "grass.ohm_threshold_summer_winter" in e.yaml_path
        and (e.rule_id == "active_scheme_nulls" or "active_scheme_nulls" in e.also_reported_by)
        for e in entries
    ), entries


@pytest.mark.parametrize("route", ROUTES)
def test_r3_malformed_land(tmp_path, route):
    def mutate(cfg):
        _props(cfg)["land_cover"] = []

    passed, entries = _run(route, _write(tmp_path, (mutate,)))
    assert not passed
    for rule in (
        "vegetation_albedo_range",
        "deciduous_porosity_range",
        "soil_depth_capacity",
        "drainage_blocks_present",
    ):
        assert "sites[0].properties.land_cover" in "".join(
            _skip_notices(entries, rule)
        ), entries


@pytest.mark.parametrize("route", ROUTES)
def test_r3_omitted_evergreen(tmp_path, route):
    def mutate(cfg):
        _unknown_scheme(cfg)
        del _props(cfg)["land_cover"]["evetr"]
        cfg["sites"][0]["initial_states"]["evetr"]["alb_id"] = 0.9

    passed, entries = _run(route, _write(tmp_path, (mutate,)))
    assert not passed
    assert _reported(entries, "alb_id (0.9) must be in range"), entries


@pytest.mark.parametrize("route", ROUTES)
@pytest.mark.parametrize("key", ["land_cover.paved.sfr", "*"])
def test_r3_literal_extra(tmp_path, route, key):
    def mutate(cfg):
        _missing_drainage(cfg)
        _props(cfg)[key] = 42

    passed, entries = _run(route, _write(tmp_path, (mutate,)))
    assert not passed
    assert _reported(entries, _DRAINAGE_FINDING), entries
    assert not _skip_notices(entries, "drainage_blocks_present")


@pytest.mark.parametrize("field", ["sites", "model"])
def test_r3_missing_live_attribute(field):
    config = SUEWSConfig.from_dict(copy.deepcopy(_sample()))
    del config.__dict__[field]
    report = validate_config(config, forcing="off")
    assert not report.is_config_runnable
    assert any(i.rule_id == "invalid_model_state" for i in report.errors)


@pytest.mark.parametrize("forcing", ["on", "off"])
def test_r3_model_record(tmp_path, forcing):
    report = validate_config(_write(tmp_path, (_missing_drainage,)), forcing=forcing)
    (drainage_rec,) = [
        r for r in report.rule_evaluations if r["rule_id"] == "drainage_blocks_present"
    ]
    assert any(_DRAINAGE_FINDING in i.message for i in report.errors)
    assert drainage_rec["blocks"] and drainage_rec["issue_count"] == sum(
        i.rule_id == "drainage_blocks_present" for i in report.issues
    )


def test_r3_bound_paths():
    cfg = copy.deepcopy(_sample())
    cfg["model"]["control"].update(start_time="bad", end_time="bad")
    report = validate_config(cfg, forcing="off")
    assert {i.yaml_path for i in report.errors if i.category == "INITIALIZATION"} == {
        "model.control.start_time",
        "model.control.end_time",
    }
    geo_rec = next(
        r for r in report.rule_evaluations if r["rule_id"] == "geographic"
    )
    assert geo_rec["status"] == "blocked"
    assert geo_rec["reason"] == "invalid_input"
    assert "model.control.start_time" in (geo_rec.get("blocked_by") or ())


def test_r3_roughness_keeps_other_site():
    cfg = copy.deepcopy(_sample())
    _second_site(cfg).update(z0m_in=6.0, zdm_in=5.0)
    _props(cfg)["z0m_in"] = "bad"
    report = validate_config(cfg, forcing="off")
    rough_rec = next(
        r for r in report.rule_evaluations if r["rule_id"] == "roughness_length_order"
    )
    assert rough_rec["status"] == "blocked"
    assert rough_rec["reason"] == "invalid_input"
    assert "sites[0].properties.z0m_in" in (rough_rec.get("blocked_by") or ())
    assert [
        i.message for i in report.errors if i.rule_id == "roughness_length_order"
    ] == ["Second: z0m_in (6.0) must be less than zdm_in (5.0)"]


@pytest.mark.parametrize("route", ROUTES)
def test_r4_ohm_nulls(tmp_path, route):
    def mutate(cfg):
        cfg["model"]["physics"].update(storage_heat=1, ohm_inc_qf=0)
        _props(cfg)["land_cover"]["grass"].update(
            ohm_threshold_wet_dry="bad", ohm_threshold_summer_winter=None
        )
        # Zero-fraction surface (evetr.sfr == 0) is still read by OHM, and a
        # malformed sfr on it must not suppress its OHM null check.
        _props(cfg)["land_cover"]["evetr"].update(
            sfr="bad", ohm_threshold_summer_winter=None
        )

    passed, entries = _run(route, _write(tmp_path, (mutate,)))
    assert not passed
    assert "grass.ohm_threshold_wet_dry" in "".join(
        _skip_notices(entries, "active_scheme_nulls")
    )
    assert any(
        e.severity == "ERROR"
        and "grass.ohm_threshold_summer_winter" in e.yaml_path
        and (e.rule_id == "active_scheme_nulls" or "active_scheme_nulls" in e.also_reported_by)
        for e in entries
    ), entries
    assert any(
        e.severity == "ERROR"
        and "evetr.ohm_threshold_summer_winter" in e.yaml_path
        and (e.rule_id == "active_scheme_nulls" or "active_scheme_nulls" in e.also_reported_by)
        for e in entries
    ), entries


@pytest.mark.parametrize("route", ROUTES)
@pytest.mark.parametrize("profile", ["irrigation", "emissions"])
def test_r4_profile_days(tmp_path, route, profile):
    def mutate(cfg):
        if profile == "irrigation":
            _invalid_daywat(cfg)
            irrigation = _props(cfg)["irrigation"]
            irrigation["daywat"]["tuesday"] = 1
            irrigation["daywatper"]["tuesday"] = None
        else:
            heat = _props(cfg)["anthropogenic_emissions"]["heat"]
            heat["baset_cooling"].update(working_day="bad", holiday=None)
            heat["baset_heating"]["working_day"] = None

    passed, entries = _run(route, _write(tmp_path, (mutate,)))
    assert not passed
    bad, expected = (
        ("daywat.monday", ["daywatper.tuesday"])
        if profile == "irrigation"
        else (
            "baset_cooling.working_day",
            ["baset_cooling.holiday", "baset_heating.working_day"],
        )
    )
    assert bad in "".join(_skip_notices(entries, "active_scheme_nulls"))
    for field in expected:
        assert any(
            e.severity == "ERROR"
            and e.rule_id == "active_scheme_nulls"
            and field in e.message
            for e in entries
        ), entries


@pytest.mark.parametrize("route", ROUTES)
@pytest.mark.parametrize("fault", ["weekday", "extra"])
def test_r4_irrigation_fraction(tmp_path, route, fault):
    def mutate(cfg):
        land = _props(cfg)["land_cover"]
        land["grass"]["irrigation_fraction"] = None
        if fault == "weekday":
            _invalid_daywat(cfg)
        else:
            land["*"] = 42

    passed, entries = _run(route, _write(tmp_path, (mutate,)))
    assert not passed
    assert any(
        e.severity == "ERROR"
        and (
            e.rule_id == "irrigation_engine_inputs_present"
            or "irrigation_engine_inputs_present" in e.also_reported_by
        )
        and "grass.irrigation_fraction" in e.yaml_path
        for e in entries
    ), entries
    skips = _skip_notices(entries, "irrigation_engine_inputs_present")
    if fault == "weekday":
        assert "daywat.monday" in "".join(skips)
    else:
        assert not skips


@pytest.mark.parametrize("route", ROUTES)
def test_r4_owner_validator(tmp_path, route):
    def mutate(cfg):
        cfg["model"]["physics"].update(storage_heat=6, ohm_inc_qf=0)
        _props(cfg).update(timezone=999, lambda_c=True)

    cfg_path = _write(tmp_path, (mutate,))
    passed, entries = _run(route, cfg_path)
    assert not passed
    # Applying science fixes resolves the timezone before the model check.
    expected = "lambda_c must be numeric" if route == "dry_run_apply" else "timezone"
    assert _reported(entries, expected)
    if route == "dry_run_apply":
        assert "lambda_c" in "".join(_skip_notices(entries, "dyohm_storage_inputs"))
    else:
        evals = _rule_evaluations(route, cfg_path)
        rec = next(r for r in evals if r["rule_id"] == "dyohm_storage_inputs")
        assert rec["status"] == "blocked" and any(
            "lambda_c" in p for p in rec.get("blocked_by", ())
        )


@pytest.mark.parametrize("route", ROUTES)
def test_r4_loader_refusal(tmp_path, route):
    def mutate(cfg):
        cfg["sites"][0]["initial_states"]["qn_surfs"] = [1]
        _paved(cfg)["sfr"] = 1.2
        _missing_drainage(cfg)

    passed, entries = _run(route, _write(tmp_path, (mutate,)))
    assert not passed and _reported(entries, "qn_surfs")
    assert "paved.sfr" in "".join(_skip_notices(entries, "drainage_blocks_present"))
    assert not _reported(entries, _DRAINAGE_FINDING)


@pytest.mark.parametrize("route", ROUTES)
def test_r4_root_field(tmp_path, route):
    def mutate(cfg):
        _invalid_daywat(cfg)
        cfg["strict_initial_state_bounds"] = "bad"
        cfg["sites"][0]["initial_states"]["evetr"]["alb_id"] = 0.9

    cfg_path = _write(tmp_path, (mutate,))
    passed, entries = _run(route, cfg_path)
    assert not passed
    evals = _rule_evaluations(route, cfg_path)
    rec = next(r for r in evals if r["rule_id"] == "vegetation_albedo_range")
    assert rec["status"] == "blocked" and "strict_initial_state_bounds" in (
        rec.get("blocked_by") or ()
    )
    assert not _reported(entries, "alb_id (0.9) must be in range")


@pytest.mark.parametrize("route", ROUTES)
def test_r4_thermal_arrays(tmp_path, route):
    def mutate(cfg):
        cfg["model"]["physics"].update(storage_heat=6, ohm_inc_qf=0)
        layers = _props(cfg)["land_cover"]["bldgs"]["thermal_layers"]
        layers.update(dz=123, k=[])

    passed, entries = _run(route, _write(tmp_path, (mutate,)))
    assert not passed
    assert "thermal_layers.dz" in "".join(
        _skip_notices(entries, "dyohm_storage_inputs")
    )
    assert _reported(entries, "thermal_layers.k must be a non-empty list")
    assert not _reported(entries, "thermal_layers.dz must be a non-empty list")


@pytest.mark.parametrize("route", ROUTES)
def test_r4_inactive_dyohm(tmp_path, route):
    def mutate(cfg):
        cfg["model"]["physics"].update(storage_heat=1, ohm_inc_qf=0)
        _props(cfg)["lambda_c"] = True

    passed, entries = _run(route, _write(tmp_path, (mutate,)))
    assert not passed and _reported(entries, "lambda_c")
    assert not _skip_notices(entries, "dyohm_storage_inputs")


def test_r4_incomplete_record(monkeypatch):
    def crash(*args, **kwargs):
        raise RuntimeError("unexpected model failure")

    monkeypatch.setattr(SUEWSConfig, "_validate_raw_mapping", crash)
    report = validate_config(copy.deepcopy(_sample()), forcing="off")
    (record,) = [r for r in report.rule_evaluations if r["rule_id"] == "pydantic_model"]
    errors = [i for i in report.errors if i.rule_id == "pydantic_model"]
    assert errors and errors[0].code == "validator.internal_error"
    assert record["issue_count"] == len(errors)
    assert record["status"] == "incomplete"
    assert "unexpected model failure" in record["error"]
    assert record.get("verdict") != "needs_input"


def test_r5_observed_water_ignores_daywat_placeholder():
    cfg = copy.deepcopy(_sample())
    cfg["model"]["physics"]["water_use"] = 1
    _props(cfg)["irrigation"]["daywat"]["monday"] = 0.5
    report = validate_config(cfg, forcing="off")
    assert report.is_config_runnable, report.to_text()
    assert not any(
        r.get("status") == "blocked" for r in report.rule_evaluations
    ), report.to_text()


def test_r5_irrigation_split_instances():
    cfg = copy.deepcopy(_sample())
    cfg["model"]["physics"]["water_use"] = 1
    irr = _props(cfg)["irrigation"]
    irr["daywat"]["monday"] = 0.5
    irr["internalwateruse_h"] = None
    report = validate_config(cfg, forcing="off")
    assert not report.is_config_runnable
    assert any(
        i.code == "field.missing"
        and i.rule_id == "irrigation_engine_inputs_present"
        and "internalwateruse_h" in i.message
        for i in report.errors
    ), report.to_text()
    assert not any(
        r.get("status") == "blocked" and r.get("rule_id") == "irrigation_engine_inputs_present"
        for r in report.rule_evaluations
    ), report.to_text()

    cfg2 = copy.deepcopy(_sample())
    irr2 = _props(cfg2)["irrigation"]
    irr2["daywat"]["monday"] = "bad"
    irr2["daywat"]["tuesday"] = 1
    irr2["h_maintain"] = None
    irr2["internalwateruse_h"] = None
    irr2["faut"] = 2.0
    report2 = validate_config(cfg2, forcing="off")
    assert not report2.is_config_runnable
    assert any(
        i.code == "field.missing"
        and i.rule_id == "irrigation_engine_inputs_present"
        and "h_maintain" in i.message
        for i in report2.errors
    ), report2.to_text()
    assert any(
        i.code == "field.missing"
        and i.rule_id == "irrigation_engine_inputs_present"
        and "internalwateruse_h" in i.message
        for i in report2.errors
    ), report2.to_text()
    irr_rec2 = next(
        r
        for r in report2.rule_evaluations
        if r["rule_id"] == "irrigation_engine_inputs_present"
    )
    assert irr_rec2["status"] == "blocked"
    blocked_text = " ".join(irr_rec2.get("blocked_by") or ())
    assert "faut" in blocked_text
    assert "daywat.monday" not in blocked_text


def test_r5_heat_always_ignores_bad_emissions_switch():
    cfg = copy.deepcopy(_sample())
    cfg["model"]["physics"]["emissions"] = "not_a_method"
    _props(cfg)["anthropogenic_emissions"]["heat"]["baset_cooling"]["working_day"] = (
        None
    )
    report = validate_config(cfg, forcing="off")
    assert not report.is_config_runnable
    assert any(
        i.code == "field.needed_by_scheme"
        and i.rule_id == "active_scheme_nulls"
        and "baset_cooling.working_day" in i.message
        for i in report.errors
    ), report.to_text()


def test_r5_lax_bool_output_freq_not_skipped():
    cfg = copy.deepcopy(_sample())
    _unknown_scheme(cfg)
    cfg["model"]["control"]["tstep"] = 300
    cfg["model"]["control"]["output"]["freq"] = True
    report = validate_config(cfg, forcing="off")
    assert not report.is_config_runnable
    assert not any(
        r.get("status") == "blocked" and r.get("rule_id") == "output_frequency_timestep"
        for r in report.rule_evaluations
    ), report.to_text()


def test_r5_albedo_endpoints_run_when_initial_blocked():
    cfg = copy.deepcopy(_sample())
    cfg["strict_initial_state_bounds"] = "bad"
    evetr = _props(cfg)["land_cover"]["evetr"]
    evetr["alb_min"] = 0.8
    evetr["alb_max"] = 0.2
    cfg["sites"][0]["initial_states"]["evetr"]["alb_id"] = 0.9
    report = validate_config(cfg, forcing="off")
    assert not report.is_config_runnable
    assert any(
        i.rule_id == "vegetation_albedo_range" and "alb_min" in i.message
        for i in report.errors
    ), report.to_text()
    assert not any("alb_id (0.9) must be in range" in i.message for i in report.errors)
    alb_rec = next(
        r for r in report.rule_evaluations if r["rule_id"] == "vegetation_albedo_range"
    )
    assert alb_rec["status"] == "blocked"
    assert alb_rec["reason"] == "invalid_input"
    assert any(
        "strict_initial_state_bounds" in p for p in (alb_rec.get("blocked_by") or ())
    ), report.to_text()


def test_r5_biogenic_null_fields_independent():
    cfg = copy.deepcopy(_sample())
    cfg["model"]["physics"]["emissions"] = 35
    land = _props(cfg)["land_cover"]
    land["evetr"]["sfr"] = {"value": 0.05}
    paved_sfr = land["paved"]["sfr"]
    if isinstance(paved_sfr, dict):
        paved_sfr["value"] = round(float(paved_sfr["value"]) - 0.05, 6)
    else:
        land["paved"]["sfr"] = round(float(paved_sfr) - 0.05, 6)
    evetr = land["evetr"]
    evetr["alpha_enh_bioco2"] = "bad"
    evetr["beta_enh_bioco2"] = None
    evetr["min_res_bioco2"] = None
    report = validate_config(cfg, forcing="off")
    assert not report.is_config_runnable
    assert any(
        i.code == "field.needed_by_scheme"
        and (i.rule_id == "active_scheme_nulls" or "active_scheme_nulls" in i.also_reported_by)
        and "beta_enh_bioco2" in (i.yaml_path or "")
        for i in report.errors
    ), report.to_text()
    assert any(
        i.code == "field.needed_by_scheme"
        and (i.rule_id == "active_scheme_nulls" or "active_scheme_nulls" in i.also_reported_by)
        and "min_res_bioco2" in (i.yaml_path or "")
        for i in report.errors
    ), report.to_text()
    asn_rec = next(
        r for r in report.rule_evaluations if r["rule_id"] == "active_scheme_nulls"
    )
    assert asn_rec["status"] == "blocked"
    assert asn_rec["reason"] == "invalid_input"
    assert any(
        "alpha_enh_bioco2" in p for p in (asn_rec.get("blocked_by") or ())
    ), report.to_text()


def test_r6_hourly_profile_isolated_from_bad_sfr():
    cfg = copy.deepcopy(_sample())
    _paved(cfg)["sfr"] = 1.2
    _props(cfg)["anthropogenic_emissions"]["heat"]["ahprof_24hr"]["working_day"].pop(
        "23", None
    )
    report = validate_config(cfg, forcing="off")
    assert not report.is_config_runnable
    assert any(
        i.rule_id == "hourly_profile_complete" and "ahprof_24hr" in i.message
        for i in report.errors
    ), report.to_text()
    assert not any(
        r.get("status") == "blocked" and r.get("rule_id") == "hourly_profile_complete"
        for r in report.rule_evaluations
    ), report.to_text()


def test_r6_observed_water_filters_daywat_switch_with_other_error():
    cfg = copy.deepcopy(_sample())
    cfg["model"]["physics"]["water_use"] = 1
    _props(cfg)["irrigation"]["daywat"]["monday"] = 0.5
    _props(cfg)["anthropogenic_emissions"]["heat"]["ahprof_24hr"]["working_day"].pop(
        "23", None
    )
    report = validate_config(cfg, forcing="off")
    assert not report.is_config_runnable
    assert any(
        i.rule_id == "hourly_profile_complete" and "ahprof_24hr" in i.message
        for i in report.errors
    ), report.to_text()
    assert not any(
        r.get("status") == "blocked"
        and any("daywat" in p for p in (r.get("blocked_by") or ()))
        for r in report.rule_evaluations
    ), report.to_text()


def test_r7_biogenic_enh_blocked_when_only_veg_sfr_out_of_range():
    cfg = copy.deepcopy(_sample())
    cfg["model"]["physics"]["emissions"] = 35
    land = _props(cfg)["land_cover"]
    land["evetr"]["sfr"] = 0.0
    land["dectr"]["sfr"] = 0.0
    land["grass"]["sfr"] = 1.2
    land["evetr"]["alpha_enh_bioco2"] = None
    report = validate_config(cfg, forcing="off")
    assert not report.is_config_runnable
    assert not any(
        i.code == "field.needed_by_scheme" and "alpha_enh_bioco2" in i.message
        for i in report.errors
    ), report.to_text()
    asn_rec = next(
        r for r in report.rule_evaluations if r["rule_id"] == "active_scheme_nulls"
    )
    assert asn_rec["status"] == "blocked"
    assert asn_rec["reason"] == "invalid_input"
    assert any(
        "grass.sfr" in p for p in (asn_rec.get("blocked_by") or ())
    ), report.to_text()


def test_r7_hourly_profile_short_circuits_established_activity():
    cfg = copy.deepcopy(_sample())
    irr = _props(cfg)["irrigation"]
    irr["daywat"]["monday"] = "bad"
    irr["daywat"]["tuesday"] = 1
    irr["wuprofa_24hr"]["working_day"].pop("23", None)
    report = validate_config(cfg, forcing="off")
    assert not report.is_config_runnable
    assert any(
        i.rule_id == "hourly_profile_complete" and "wuprofa_24hr" in i.message
        for i in report.errors
    ), report.to_text()

    cfg2 = copy.deepcopy(_sample())
    cfg2["model"]["physics"]["snow"] = 1
    _paved(cfg2)["sfr"] = 1.2
    _props(cfg2)["snow"]["snow_profile_24hr"]["working_day"].pop("23", None)
    report2 = validate_config(cfg2, forcing="off")
    assert not report2.is_config_runnable
    assert any(
        i.rule_id == "hourly_profile_complete" and "snow_profile_24hr" in i.message
        for i in report2.errors
    ), report2.to_text()
