"""A finding's ``code`` names its problem, the same from every check (gh#2870).

The code of a rule's own problem is in that rule's row of the rule table
(``test_validator_rule_catalogue.py``). This file holds what a row cannot show:
one value that several checks refuse has one code, a rule that finds several
kinds of problem names each kind, and no finding can carry a code that
``PROBLEM_CODES`` does not know.
"""

from __future__ import annotations

import ast
from pathlib import Path
import re
from typing import Any

from edited_sample import sample_with
import pytest
import yaml

from supy.cmd.validate_render import render
from supy.data_model.core import SUEWSConfig
from supy.data_model.validation import (
    ValidationOptions,
    problem_codes,
    validate,
    validate_config,
)
from supy.data_model.validation.applicability import inspect_switches
from supy.data_model.validation.catalogue.rules_core import (
    RulesRegistry,
    ValidationContext,
    ValidationResult,
)
from supy.data_model.validation.pipeline.report_schema import Issue
from supy.data_model.validation.problem_codes import PROBLEM_CODES

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID"),
]

NAN = float("nan")
SPARTACUS = {"spartacus": {"ldown": "air"}}
_PHYSICS = "model.physics"
_SITE = "sites[0].properties"
_COVER = f"{_SITE}.land_cover"
_STATES = "sites[0].initial_states"
_HEAT = f"{_SITE}.anthropogenic_emissions.heat"
_WAYS = [
    f"to_{name}"
    for name in ("bldgs", "evetr", "dectr", "grass", "bsoil", "water", "runoff")
]


#: What the values below need switched on, and for each path the rule that speaks for
#: all checks there, with the values to try and the one code each must get.
_REFUSED: list[tuple[dict[str, Any], dict[tuple[str, str], list[tuple[Any, str]]]]] = [
    (
        {f"{_PHYSICS}.snow": "enabled"},
        {
            (f"{_SITE}.lat", "geographic"): [
                (None, "field.missing"),
                (NAN, "value.not_finite"),
                ("north", "value.wrong_type"),
                (10**400, "value.not_finite"),
            ],
            (f"{_SITE}.lng", "geographic"): [(NAN, "value.not_finite")],
            (f"{_SITE}.z", "forcing_height"): [("x", "value.wrong_type")],
            (f"{_SITE}.z0m_in", "site_required_scheme_fields"): [
                (None, "field.needed_by_scheme"),
                (..., "field.needed_by_scheme"),
            ],
            (f"{_SITE}.no_such_field", "pydantic_model"): [(NAN, "field.unknown")],
            (f"{_SITE}.conductance.g_max", "conductance_parameters_present"): [
                (None, "field.needed_by_scheme")
            ],
            (f"{_HEAT}.ahprof_24hr.holiday", "pydantic_model"): [
                (..., "field.needed_by_scheme")
            ],
            (f"{_COVER}.paved.sfr", "land_cover"): [
                (NAN, "value.not_finite"),
                ("abc", "value.wrong_type"),
                (True, "value.wrong_type"),
            ],
            (f"{_COVER}.paved.sfr", "surface_inputs_present"): [
                (None, "field.missing")
            ],
            (f"{_COVER}.paved.ohm_threshold_summer_winter", "active_scheme_nulls"): [
                (None, "field.needed_by_scheme")
            ],
            (f"{_COVER}.paved.waterdist", "water_distribution_routing"): [
                (dict.fromkeys(_WAYS, 0.5), "land_cover.water_routing")
            ],
            (f"{_COVER}.bldgs.faibldg", "land_cover"): [
                (NAN, "value.not_finite"),
                ("wide", "value.wrong_type"),
            ],
            (f"{_SITE}.snow.tau_cold_snow", "schema_completeness"): [
                (None, "field.needed_by_scheme")
            ],
            (f"{_SITE}.snow.tau_cold_snow", "pydantic_model"): [
                ("abc", "value.wrong_type"),
                ({"value": None}, "field.needed_by_scheme"),
            ],
            (f"{_SITE}.snow.narp_emissivity_snow", "pydantic_model"): [
                (1.5, "value.out_of_range")
            ],
            (f"{_SITE}.snow.precipitation_threshold_albedo_reset", "pydantic_model"): [
                (-1.0, "value.out_of_range")
            ],
            (f"{_STATES}.paved.snowpack", "pydantic_model"): [
                (NAN, "value.not_finite"),
                (-1.0, "value.out_of_range"),
            ],
            (f"{_STATES}.paved.snowpack", "schema_completeness"): [
                (None, "field.needed_by_scheme")
            ],
            (f"{_STATES}.paved.snowfrac", "pydantic_model"): [
                ("abc", "value.wrong_type")
            ],
            (f"{_STATES}.bldgs", "schema_completeness"): [
                (None, "field.missing")
            ],
        },
    ),
    (
        {f"{_PHYSICS}.net_radiation": SPARTACUS, f"{_PHYSICS}.storage_heat": "ehc"},
        {
            (f"{_SITE}.vertical_layers.nlayer", "vertical_layer_dimensions"): [
                (0, "value.out_of_range"),
                ("abc", "value.wrong_type"),
                (2.5, "value.wrong_type"),
                (16, "vertical_layers.too_many"),
            ],
        },
    ),
    (
        {f"{_PHYSICS}.stebbs.enabled": 1},
        {
            (f"{_PHYSICS}.net_radiation", "invalid_field_value"): [
                (999, "scheme.unknown_name"),
                ({"value": 999}, "scheme.unknown_name"),
                ([1], "value.wrong_type"),
                ({"value": [1]}, "value.wrong_type"),
            ],
            (f"{_PHYSICS}.stability", "invalid_field_value"): [
                (1.5, "value.wrong_type"),
                ({"value": 1.5}, "value.wrong_type"),
            ],
            (f"{_PHYSICS}.water_use", "physics_params"): [(None, "field.missing")],
            (f"{_PHYSICS}.stebbs.capacitance", "physics_params"): [
                (None, "field.needed_by_scheme")
            ],
        },
    ),
    (
        {},
        {
            ("model.control.output.freq", "output_frequency_timestep"): [
                (100, "output.frequency_timestep")
            ],
            # The model does not read this block here, but NaN is refused all the same.
            (f"{_SITE}.snow", "pydantic_model"): [
                ({"snow_albedo_max": NAN}, "value.not_finite"),
                ({"snow_albedo_max": {"value": NAN}}, "value.not_finite"),
            ],
            ("sites", "site_structure"): [
                ("x", "value.wrong_type"),
                (None, "field.missing"),
            ],
            ("sites[0]", "site_structure"): [
                (3, "value.wrong_type"),
                (None, "field.missing"),
            ],
        },
    ),
]


def _each_value() -> list:
    return [
        pytest.param(needs, path, rule_id, value, code, id=f"{path}={str(value)[:20]}")
        for needs, table in _REFUSED
        for (path, rule_id), entries in table.items()
        for value, code in entries
    ]


@pytest.mark.parametrize("needs", [needs for needs, _ in _REFUSED])
def test_without_the_refused_values_the_configurations_are_loaded(needs) -> None:
    SUEWSConfig.from_dict(sample_with(needs))


@pytest.mark.parametrize(("needs", "path", "rule_id", "value", "code"), _each_value())
def test_all_checks_give_a_refused_value_the_same_code(
    needs, path, rule_id, value, code
) -> None:
    """The value is the only one refused, or it could hold back a check of another."""
    config = sample_with(needs | {path: value})

    with pytest.raises(ValueError):
        SUEWSConfig.from_dict(config)
    report = validate_config(config, mode="dev", forcing="off")

    here = re.compile(re.escape(path) + r"($|\.|\[)")
    found = [issue for issue in report.issues if here.match(str(issue.yaml_path))]
    assert {issue.code for issue in found} == {code}
    # One rule speaks for all that refuse the value there, and the general check for
    # missing fields only where no other rule knows the field.
    assert {issue.rule_id for issue in found if issue.yaml_path == path} == {rule_id}
    for issue in report.issues:
        if issue.rule_id == "schema_completeness":
            assert set(issue.also_reported_by) <= {"pydantic_model"}, issue.yaml_path


@pytest.mark.parametrize(
    ("switch", "body", "code"),
    [
        ("net_radiation", {"narp": None}, "field.needed_by_scheme"),
        ("net_radiation", {"narp": {"ldown": None}}, "field.needed_by_scheme"),
        ("net_radiation", {"narp": {"ldown": "bogus"}}, "scheme.unknown_name"),
        ("net_radiation", {"narp": [1]}, "value.wrong_type"),
        ("storage_heat", {"ohm": "x"}, "value.wrong_type"),
    ],
)
def test_a_known_scheme_with_a_bad_body_is_not_an_unknown_scheme(
    switch, body, code
) -> None:
    path = f"{_PHYSICS}.{switch}"

    errors = inspect_switches(sample_with({path: body})).switch_errors

    assert {key: error.code for key, error in errors.items()} == {path: code}


@pytest.mark.parametrize(
    ("rule_id", "edits", "codes"),
    [
        (
            "land_cover",
            {f"{_SITE}.land_cover.paved.sfr": 0.4},
            {"land_cover.fraction_sum", "land_cover.surface_inactive"},
        ),
        (
            "hourly_profile_complete",
            {
                f"{_HEAT}.ahprof_24hr.working_day.25": 1.0,
                f"{_SITE}.irrigation.wuprofm_24hr": None,
                f"{_SITE}.irrigation.daywat.monday": 1.0,
            },
            {"profile.bad_keys", "field.needed_by_scheme"},
        ),
        (
            "hourly_profile_complete",
            {f"{_HEAT}.ahprof_24hr": "TBD"},
            {"profile.incomplete"},
        ),
        (
            "spartacus_geometry",
            {
                f"{_PHYSICS}.net_radiation": SPARTACUS,
                f"{_SITE}.vertical_layers.building_frac": [0.9, 0.9, 0.0],
                f"{_SITE}.vertical_layers.veg_frac": [0.0, 0.2, 0.0],
                f"{_SITE}.vertical_layers.veg_scale": [0.0, 10.0, 0.0],
                f"{_SITE}.land_cover.bldgs.bldgh": 500.0,
            },
            {
                "spartacus.fraction_sum",
                "spartacus.ground_veg_missing",
                "spartacus.height_exceeds_domain",
                "spartacus.veg_above_canopy",
            },
        ),
        (
            "snow_parameter_order",
            {
                f"{_PHYSICS}.snow": "enabled",
                f"{_SITE}.snow.snow_albedo_min": 0.95,
                f"{_SITE}.snow.narp_emissivity_snow": 1.5,
                f"{_SITE}.snow.precipitation_threshold_albedo_reset": NAN,
                f"{_SITE}.snow.tau_cold_snow": None,
                f"{_SITE}.snow.tau_melting_snow": "abc",
            },
            {
                "value.wrong_order",
                "value.out_of_range",
                "value.not_finite",
                "field.needed_by_scheme",
                "value.wrong_type",
            },
        ),
        (
            "snow_initial_states_range",
            {
                f"{_PHYSICS}.snow": "enabled",
                f"{_STATES}.snowalb": NAN,
                f"{_STATES}.paved": None,
                f"{_STATES}.bldgs.snowfrac": 1.5,
            },
            {"value.not_finite", "field.missing", "value.out_of_range"},
        ),
    ],
)
def test_a_rule_names_each_kind_of_problem_it_finds(rule_id, edits, codes) -> None:
    results = RulesRegistry.rules[rule_id](ValidationContext(sample_with(edits)))

    assert {result.code for result in results} == codes


def test_a_short_layer_list_is_reported_once_beside_its_other_problem() -> None:
    """Two checks find the wrong length; only one of them finds the NaN."""
    path = f"{_SITE}.vertical_layers.height"
    edits = {
        f"{_PHYSICS}.storage_heat": "ehc",
        f"{_PHYSICS}.ohm_inc_qf": "exclude",
        path: [0.0, NAN, 24.0],
    }

    report = validate_config(sample_with(edits), forcing="off", science_fixes="off")

    assert sorted(i.code for i in report.issues if i.yaml_path == path) == [
        "value.not_finite",
        "vertical_layers.dimension_mismatch",
    ]


@pytest.mark.parametrize(
    "document",
    [
        {
            "model.physics.net_radiation": (
                {"value": 3, "no_such_key": 1},
                "field.unknown",
            ),
            "model.physics.storage_heat": (9999, "scheme.unknown_name"),
            "model.physics.emissions": ({"value": 999}, "scheme.unknown_name"),
            "model.physics.roughness_sublayer": (
                {"value": 999.0},
                "scheme.unknown_name",
            ),
            "model.physics.soil_moisture": (999.0, "scheme.unknown_name"),
            "model.physics.water_use": ([1], "value.wrong_type"),
            "model.physics.snow_use": ({"value": [1]}, "value.wrong_type"),
            "model.physics.stability": (1.5, "value.wrong_type"),
            "model.physics.surface_conductance": ({"value": 1.5}, "value.wrong_type"),
            "model.physics.roughness_length_heat": ({"value": {}}, "value.wrong_type"),
            "model.physics.roughness_length_momentum": ({}, "field.missing"),
            "sites": ([], "value.out_of_range"),
        },
        # The message quotes the value, which here is the word for another problem.
        {"sites": ("required", "value.wrong_type")},
    ],
    ids=["every keyword", "a value that reads like another problem"],
)
def test_a_check_against_an_older_schema_uses_the_same_codes(
    document, tmp_path
) -> None:
    data: dict[str, Any] = {}
    for path, (value, _) in document.items():
        *way, last = path.split(".")
        node = data
        for step in way:
            node = node.setdefault(step, {})
        node[last] = value
    path = tmp_path / "older.yml"
    path.write_text(yaml.safe_dump(data), encoding="utf-8")

    report = validate(path, ValidationOptions(structural_schema="2026.5"))
    answer = render(report, str(path))
    expected = {path: code for path, (_, code) in document.items()}
    findings = {
        f["yaml_path"]: f["code"] for f in answer["record"]["findings"]
    }
    errors = {e.get("yaml_path"): e.get("issue_code") for e in answer["errors"]}
    assert {path: findings.get(path) for path in expected} == expected
    assert {path: errors.get(path) for path in expected} == expected


def test_no_finding_can_carry_an_unknown_code() -> None:
    for code, meaning in PROBLEM_CODES.items():
        assert re.fullmatch(r"[a-z][a-z0-9_]*\.[a-z][a-z0-9_]*", code), code
        assert meaning.strip() and meaning.isascii(), code
    with pytest.raises(TypeError):
        PROBLEM_CODES["value.new"] = "added while the program runs"

    known, unknown = "value.invalid", "value.no_such_problem"
    makers = [
        lambda code: Issue(phase="B", severity="ERROR", code=code, message="m"),
        lambda code: ValidationResult(
            status="ERROR", category="SITE", parameter="lat", message="m", code=code
        ),
    ]
    for make in makers:
        with pytest.raises(ValueError, match="Unknown problem code"):
            make(unknown)
        finding = make(known)
        with pytest.raises(ValueError, match="Unknown problem code"):
            finding.code = unknown
        assert finding.code == known


def test_the_codes_written_in_the_validator_are_those_of_the_table() -> None:
    """Find a misspelt code in a branch that no test runs, and one that is out of use.

    A string of two words with a dot between them must be a code when one of the two
    belongs to a code. Only names of model fields may follow a code's first word, as in
    ``stebbs.capacitance``.
    """
    families, problems = ({c.split(".")[i] for c in PROBLEM_CODES} for i in (0, 1))
    definitions = SUEWSConfig.model_json_schema()["$defs"].values()
    fields = {name for block in definitions for name in block.get("properties", ())}
    labels = {"land_cover.surface_fractions", "land_cover.tree_sfr", "forcing.txt"}
    package = Path(__file__).resolve().parents[2] / "src" / "supy"
    sources = {
        *(package / "data_model").rglob("*.py"),
        package / "cmd" / "validate_config.py",
    } - {package / "data_model" / "validation" / "problem_codes.py"}

    written = {
        node.value
        for source in sources
        for node in ast.walk(ast.parse(source.read_text(encoding="utf-8")))
        if isinstance(node, ast.Constant)
        and isinstance(node.value, str)
        and re.fullmatch(r"[a-z0-9_]+\.[a-z0-9_]+", node.value)
    }

    unknown = set()
    for text in written - labels - set(PROBLEM_CODES):
        first, second = text.split(".")
        if second in problems or (first in families and second not in fields):
            unknown.add(text)
    assert not unknown
    by_name = {problem_codes.CHECK_PASSED, problem_codes.RULE_FAILED}
    assert set(PROBLEM_CODES) - written == by_name
