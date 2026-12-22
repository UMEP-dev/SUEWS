"""A finding's ``code`` names its problem, separately from its ``rule_id`` (gh#2870).

Each test edits the shipped sample configuration in memory and checks the
codes the validator's public entry points report: one rule that finds two
kinds of problem gives two codes, and one problem found through two routes
(a catalogue rule and a model validator) gives one code.
"""

from __future__ import annotations

import ast
import copy
from importlib import resources
import json
from pathlib import Path
from types import MappingProxyType

from click.testing import CliRunner
from pydantic import ValidationError
import pytest
import yaml

from supy.cmd.validate_config import cli as validate_cli
from supy.data_model.core import SUEWSConfig
from supy.data_model.core.field_errors import StructuredRuleError
from supy.data_model.validation import validate_config
from supy.data_model.validation.catalogue.rules_core import ValidationResult
from supy.data_model.validation.pipeline.report_schema import Issue
from supy.data_model.validation.problem_codes import (
    ABSENT_FIELD_CODES,
    CHECK_PASSED,
    INTERNAL_ERROR,
    PARSE_FAILURE_CODES,
    PROBLEM_CODE_RE,
    PROBLEM_CODES,
    RULE_FAILED,
    is_known_problem_code,
    is_problem_code,
)

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID"),
]

_LAND_COVER = ("sites", 0, "properties", "land_cover")
_OHM_THRESHOLD = "sites[0].properties.land_cover.paved.ohm_threshold_summer_winter"


def _sample() -> dict:
    sample = resources.files("supy") / "sample_data" / "sample_config.yml"
    return yaml.safe_load(sample.read_text(encoding="utf-8"))


def _land_cover(doc: dict) -> dict:
    node = doc
    for key in _LAND_COVER:
        node = node[key]
    return node


def _model_validator_findings(doc: dict) -> list:
    """Findings the model validators raise when the loader builds *doc*."""
    with pytest.raises(ValueError) as raised:
        SUEWSConfig.from_dict(copy.deepcopy(doc))
    findings = []
    exc: BaseException | None = raised.value
    while exc is not None:
        if isinstance(exc, ValidationError):
            for err in exc.errors():
                cause = (err.get("ctx") or {}).get("error")
                if isinstance(cause, StructuredRuleError):
                    findings.extend(cause.findings)
        exc = exc.__cause__ or exc.__context__
    return findings


def test_land_cover_rule_gives_each_kind_of_problem_its_own_code() -> None:
    """A fraction-sum error and an inactive surface from one rule differ in code."""
    doc = _sample()
    paved = _land_cover(doc)["paved"]["sfr"]
    paved["value"] = round(paved["value"] - 0.03, 2)  # fractions now sum to 0.97

    report = validate_config(doc, forcing="off")
    codes = {
        issue.code: issue for issue in report.issues if issue.rule_id == "land_cover"
    }

    assert "land_cover.fraction_sum" in codes, sorted(codes)
    assert codes["land_cover.fraction_sum"].severity == "ERROR"
    assert "land_cover.surface_inactive" in codes, sorted(codes)
    assert codes["land_cover.surface_inactive"].severity == "WARNING"


def test_same_problem_has_one_code_on_catalogue_and_model_validator_routes() -> None:
    """A null field the active storage scheme reads has one code on both routes."""
    doc = _sample()
    _land_cover(doc)["paved"]["ohm_threshold_summer_winter"] = None

    model_codes = {
        finding.code
        for finding in _model_validator_findings(doc)
        if finding.path == _OHM_THRESHOLD
    }
    report = validate_config(copy.deepcopy(doc), forcing="off")
    matched = [issue for issue in report.issues if issue.yaml_path == _OHM_THRESHOLD]

    assert model_codes == {"field.needed_by_scheme"}
    assert len(matched) == 1, matched
    assert matched[0].code == "field.needed_by_scheme"
    # Different rules found it and merged into one finding carrying provenance.
    assert matched[0].also_reported_by, matched[0]


def test_code_is_a_lowercase_problem_name_distinct_from_rule_id() -> None:
    """Every finding on an invalid sample has a ``domain.problem`` code, not its rule."""
    doc = _sample()
    paved = _land_cover(doc)["paved"]["sfr"]
    paved["value"] = round(paved["value"] - 0.03, 2)

    report = validate_config(doc, forcing="off")
    issues = [issue for issue in report.issues if issue.rule_id]

    assert issues
    malformed = [
        issue.code for issue in issues if not PROBLEM_CODE_RE.fullmatch(issue.code)
    ]
    assert not malformed, malformed
    fraction_sum = next(
        issue for issue in issues if issue.code == "land_cover.fraction_sum"
    )
    assert fraction_sum.code != fraction_sum.rule_id
    assert fraction_sum.to_finding_dict()["code"] == "land_cover.fraction_sum"
    assert fraction_sum.to_finding_dict()["rule_id"] == "land_cover"


# --- Absent or null fields: the read condition decides the code -----------


def _rules_at(report, path: str) -> set[str]:
    """All rule IDs (primary or merged) that reported a finding at *path*."""
    return {
        rid
        for issue in report.issues
        if issue.yaml_path == path
        for rid in (issue.rule_id, *issue.also_reported_by)
        if rid
    }


def _codes_at(report, path: str, phase: str) -> set[str]:
    """Problem codes one pass reported at *path*, without skipped-check notes."""
    return {
        issue.code
        for issue in report.issues
        if issue.phase == phase and issue.yaml_path == path
    }


def test_null_always_read_field_is_field_missing_on_every_route() -> None:
    """A null latitude is ``field.missing`` from the catalogue and model check alike."""
    doc = _sample()
    doc["sites"][0]["properties"]["lat"] = None
    path = "sites[0].properties.lat"

    report = validate_config(doc, forcing="off")

    assert _codes_at(report, path, "B") == {"field.missing"}
    assert _codes_at(report, path, "A") == set()
    assert _codes_at(report, path, "C") == set()
    assert {"geographic", "schema_completeness", "site_required_scheme_fields"} <= _rules_at(
        report, path
    )


def test_null_physics_switch_is_field_missing_on_every_route() -> None:
    """A physics switch is always read, so a null one is ``field.missing``."""
    doc = _sample()
    doc["model"]["physics"]["stability"] = None
    path = "model.physics.stability"

    report = validate_config(doc, forcing="off")

    missing = [
        issue
        for issue in report.issues
        if issue.yaml_path == path and issue.rule_id == "physics_params"
    ]
    assert {issue.code for issue in missing} == {"field.missing"}, missing
    assert {"physics_params", "schema_completeness", "pydantic_model"} <= {
        rid for issue in missing for rid in (issue.rule_id, *issue.also_reported_by)
    }, missing


def test_null_scheme_dependent_field_is_needed_by_scheme_on_every_route() -> None:
    """A field read only under the selected roughness option keeps one code."""
    from supy.data_model.validation.pipeline.consistency_checks import (  # ruff: ignore[import-outside-top-level]
        pydantic_problem_code,
    )

    doc = _sample()
    doc["sites"][0]["properties"]["z0m_in"] = {"value": None}
    path = "sites[0].properties.z0m_in"

    report = validate_config(doc, forcing="off")

    assert _codes_at(report, path, "B") == {"field.needed_by_scheme"}
    assert _codes_at(report, path, "A") == set()
    assert "schema_completeness" in _rules_at(report, path)
    # The raw pydantic route names a null input by the same read condition,
    # whatever error type pydantic raised for it.
    assert pydantic_problem_code("float_type", path, None) == "field.needed_by_scheme"
    assert (
        pydantic_problem_code("float_type", path, {"value": None})
        == "field.needed_by_scheme"
    )
    assert (
        pydantic_problem_code("float_type", "sites[0].properties.lat", None)
        == "field.missing"
    )
    assert (
        pydantic_problem_code("greater_than_equal", path, float("nan"))
        == "value.not_finite"
    )


# --- Land-cover fractions ---------------------------------------------------


def test_land_cover_fraction_drift_fix_is_fraction_drift() -> None:
    """The automatic closure of a tiny fraction drift is not a fraction-sum error."""
    doc = _sample()
    _land_cover(doc)["paved"]["sfr"]["value"] += 5e-5

    report = validate_config(doc, forcing="off", science_fixes="apply")
    fixes = [
        issue for issue in report.issues if issue.rule_id == "land_cover_fraction_fix"
    ]

    assert fixes, report.issues
    assert {issue.code for issue in fixes} == {"land_cover.fraction_drift"}


def test_land_cover_fraction_kernel_names_null_non_finite_and_wrong_type() -> None:
    """The fraction-sum kernel splits a null, a non-finite and a non-number."""
    from supy.data_model.validation.rules.hard_invariants import (  # ruff: ignore[import-outside-top-level]
        check_land_cover_fraction_sum,
    )

    def code(raw) -> str:
        result = check_land_cover_fraction_sum({"paved": raw, "bldgs": 0.5})
        return result.violation.code

    assert code(None) == "field.missing"
    assert code({"value": None}) == "field.missing"
    assert code(float("nan")) == "value.not_finite"
    assert code({"value": float("inf")}) == "value.not_finite"
    assert code("abc") == "value.wrong_type"
    assert code({"value": "abc"}) == "value.wrong_type"


def test_land_cover_fraction_codes_agree_on_catalogue_and_model_routes() -> None:
    """A non-finite or non-numeric fraction has one code on both routes."""
    path = "sites[0].properties.land_cover.paved.sfr"
    for raw, expected in (
        (float("nan"), "value.not_finite"),
        ("abc", "value.wrong_type"),
    ):
        doc = _sample()
        _land_cover(doc)["paved"]["sfr"] = {"value": raw}

        report = validate_config(doc, forcing="off")

        assert _codes_at(report, path, "B") == {expected}, raw
        assert _codes_at(report, path, "C") == set(), raw
        assert "pydantic_model" in _rules_at(report, path), raw


# --- Hourly profiles ----------------------------------------------------------


def test_hourly_profile_bad_key_is_profile_bad_keys_on_every_route() -> None:
    """An hour key outside 1..24 is ``profile.bad_keys``; a missing hour is not."""
    profile = "sites[0].properties.anthropogenic_emissions.heat.ahprof_24hr"
    doc = _sample()
    heat = doc["sites"][0]["properties"]["anthropogenic_emissions"]["heat"]
    heat["ahprof_24hr"]["working_day"]["25"] = 1.0

    report = validate_config(copy.deepcopy(doc), forcing="off")
    catalogue = {
        issue.code
        for issue in report.issues
        if issue.rule_id == "hourly_profile_complete" and issue.yaml_path == profile
    }
    model_check = {
        issue.code
        for issue in report.issues
        if issue.phase == "C" and str(issue.yaml_path).startswith(profile)
    }

    assert catalogue == {"profile.bad_keys"}
    assert model_check == {"profile.bad_keys"}
    from supy.data_model.validation.catalogue import RulesRegistry  # noqa: PLC0415

    assert catalogue <= RulesRegistry.catalogue()["hourly_profile_complete"].effective_codes

    missing = _sample()
    day = missing["sites"][0]["properties"]["anthropogenic_emissions"]["heat"][
        "ahprof_24hr"
    ]["working_day"]
    day.pop(next(iter(day)))
    report = validate_config(missing, forcing="off")
    assert {
        issue.code
        for issue in report.issues
        if issue.rule_id == "hourly_profile_complete" and issue.yaml_path == profile
    } == {"profile.incomplete"}


# --- Codes name the problem in the input, not the action taken --------------


def test_omitted_field_is_field_omitted() -> None:
    """A field left out, which the validator fills, is ``field.omitted``."""
    doc = _sample()
    del doc["schema_version"]

    report = validate_config(doc, forcing="off")

    assert any(
        issue.code == "field.omitted" and issue.yaml_path == "schema_version"
        for issue in report.issues
    ), report.issues


def test_older_schema_is_document_schema_older() -> None:
    """A document written against an older schema is ``document.schema_older``."""
    doc = _sample()
    doc["schema_version"] = "2026.6.dev28"

    report = validate_config(doc, forcing="off")

    assert {
        issue.code for issue in report.issues if issue.rule_id == "schema_converted"
    } == {"document.schema_older"}


def test_science_fixes_name_the_condition_they_correct() -> None:
    """Suggested corrections are coded by what is wrong with the input."""
    doc = _sample()
    doc["sites"][0]["properties"]["timezone"] = {"value": 5}
    doc["sites"][0]["initial_states"]["paved"]["soilstore"] = {"value": 1.0e6}

    report = validate_config(doc, forcing="off", science_fixes="apply")

    def codes(rule_id: str) -> set[str]:
        return {issue.code for issue in report.issues if issue.rule_id == rule_id}

    # A supplied offset that differs from the site's own.
    assert codes("dls_timezone_fix") == {"geography.timezone_mismatch"}
    # An initial store above the store's capacity.
    assert codes("soilstore_initialisation") == {"value.out_of_range"}
    # Initial temperatures that differ from the climate at the start date.
    assert codes("initial_state_temperatures") == {"initial_state.seasonal_value"}


def test_thermal_layer_list_of_wrong_length_is_dimension_mismatch() -> None:
    """A material-layer list shorter than the layer count is a dimension mismatch."""
    doc = _sample()
    doc["model"]["physics"]["storage_heat"] = {"value": "ehc"}
    dz = _land_cover(doc)["paved"]["thermal_layers"]["dz"]
    dz["value"] = dz["value"][:-1]
    path = "sites[0].properties.land_cover.paved.thermal_layers.dz"

    report = validate_config(doc, forcing="off", science_fixes="off")

    assert _codes_at(report, path, "B") == {"vertical_layers.dimension_mismatch"}


# --- Vertical-layer deduplication reads a private mark, not the code ---------


def _vertical_layer_findings(edit) -> list[tuple[str, str, str]]:
    doc = _sample()
    doc["model"]["physics"]["storage_heat"] = {"value": "ehc"}
    doc["model"]["physics"]["ohm_inc_qf"] = {"value": "exclude"}
    edit(doc["sites"][0]["properties"]["vertical_layers"])
    report = validate_config(doc, mode="public", forcing="off", science_fixes="off")
    return sorted(
        (issue.phase, issue.code, issue.yaml_path)
        for issue in report.issues
        if issue.rule_id == "vertical_layer_dimensions" and issue.severity == "ERROR"
    )


def test_vertical_layer_dedup_keeps_the_findings_it_kept_before_codes() -> None:
    """The structure and science passes merge as they did before problem codes.

    A short array is reported once, by the structure pass that pads it; a
    non-finite element in the same array is a different problem and stays.
    The expected lists are what the validator reported before gh#2870.
    """
    height = "sites[0].properties.vertical_layers.height"

    def short(layers) -> None:
        layers["height"]["value"] = layers["height"]["value"][:-1]

    def short_with_nan(layers) -> None:
        values = layers["height"]["value"][:-1]
        values[1] = float("nan")
        layers["height"]["value"] = values

    def too_many(layers) -> None:
        layers["nlayer"] = {"value": 20}

    assert _vertical_layer_findings(short) == [
        ("A", "vertical_layers.dimension_mismatch", height)
    ]
    assert _vertical_layer_findings(short_with_nan) == [
        ("A", "vertical_layers.dimension_mismatch", height),
        ("B", "value.not_finite", height),
    ]
    assert _vertical_layer_findings(too_many) == [
        ("A", "vertical_layers.too_many", "sites[0].properties.vertical_layers.nlayer")
    ]


# --- A refused value is named by its value, on every route -------------------


def _codes_for(report, path: str, rule_ids: tuple[str, ...] = ()) -> set[str]:
    """Codes of every finding at *path* (or inside it) or from *rule_ids*."""
    return {
        issue.code
        for issue in report.issues
        if (
            issue.rule_id in rule_ids
            or issue.yaml_path == path
            or str(issue.yaml_path).startswith(f"{path}.")
        )
    }


def _snow_on(doc: dict) -> dict:
    doc["model"]["physics"]["snow"] = {"value": "enabled"}
    return doc


_SNOW_RULES = ("snow_parameter_order", "snow_initial_states_range")


def test_snow_checks_name_each_refused_value() -> None:
    """The snow checks split null, non-finite, mistyped, out-of-range and order."""
    snow = "sites[0].properties.snow"
    states = "sites[0].initial_states"

    def snow_param(field: str, value):
        def edit(doc: dict) -> None:
            doc["sites"][0]["properties"]["snow"][field]["value"] = value

        return edit

    def paved_state(field: str, value):
        def edit(doc: dict) -> None:
            doc["sites"][0]["initial_states"]["paved"][field]["value"] = value

        return edit

    def drop_paved(doc: dict) -> None:
        doc["sites"][0]["initial_states"]["paved"] = None

    cases = (
        (
            snow_param("tau_cold_snow", None),
            f"{snow}.tau_cold_snow",
            "field.needed_by_scheme",
        ),
        (
            snow_param("tau_cold_snow", "abc"),
            f"{snow}.tau_cold_snow",
            "value.wrong_type",
        ),
        (
            snow_param("narp_emissivity_snow", 1.5),
            f"{snow}.narp_emissivity_snow",
            "value.out_of_range",
        ),
        (
            snow_param("precipitation_threshold_albedo_reset", -1.0),
            f"{snow}.precipitation_threshold_albedo_reset",
            "value.out_of_range",
        ),
        (
            snow_param("snow_albedo_min", 0.95),
            f"{snow}.snow_albedo_min",
            "value.wrong_order",
        ),
        (
            paved_state("snowpack", float("nan")),
            f"{states}.paved.snowpack",
            "value.not_finite",
        ),
        (paved_state("snowpack", None), f"{states}.paved.snowpack", "field.missing"),
        (
            paved_state("snowpack", -1.0),
            f"{states}.paved.snowpack",
            "value.out_of_range",
        ),
        (
            paved_state("snowfrac", "abc"),
            f"{states}.paved.snowfrac",
            "value.wrong_type",
        ),
        (drop_paved, f"{states}.paved", "field.missing"),
    )
    for edit, path, expected in cases:
        doc = _snow_on(_sample())
        edit(doc)

        report = validate_config(doc, forcing="off", mode="dev")
        codes = _codes_for(report, path, _SNOW_RULES)

        assert codes == {expected}, (path, expected, codes)


def test_snow_kernels_name_each_refused_value() -> None:
    """The shared snow kernels give each diagnostic its own code.

    The catalogue rules and the model validator both report these pairs; their
    agreement is pinned in ``test_validator_wave2_p6_snow``.
    """
    from supy.data_model.validation.rules import snow_kernels  # ruff: ignore[import-outside-top-level]

    values = {
        "water_holding_capacity_min": 0.2,
        "water_holding_capacity_max": 0.1,
        "snow_albedo_min": 0.2,
        "snow_albedo_max": 0.9,
        "narp_emissivity_snow": 1.5,
        "precipitation_threshold_albedo_reset": float("nan"),
        "tau_cold_snow": None,
        "tau_melting_snow": "abc",
    }
    assert [code for code, _ in snow_kernels.check_snow_parameters("S", values)] == [
        "value.not_finite",
        "field.needed_by_scheme",
        "value.wrong_type",
        "value.wrong_order",
        "value.out_of_range",
    ]
    states = {"paved": None, "bldgs": dict.fromkeys(snow_kernels.STATE_FIELDS, 0.0)}
    states["bldgs"]["snowfrac"] = 1.5
    assert [
        code for code, _ in snow_kernels.check_snow_states("S", float("inf"), states)
    ] == ["value.not_finite", "field.missing", "value.out_of_range"]


def test_refused_site_scalars_have_one_code_on_every_route() -> None:
    """NaN coordinates, a NaN or text ``faibldg`` and a text ``z`` agree across routes."""
    props = "sites[0].properties"

    def set_value(*keys: str, value) -> object:
        def edit(doc: dict) -> None:
            node = doc["sites"][0]["properties"]
            for key in keys[:-1]:
                node = node[key]
            node[keys[-1]] = {"value": value}

        return edit

    cases = (
        (set_value("lat", value=float("nan")), f"{props}.lat", "value.not_finite"),
        (set_value("lng", value=float("nan")), f"{props}.lng", "value.not_finite"),
        (set_value("lat", value="north"), f"{props}.lat", "value.wrong_type"),
        (
            set_value("land_cover", "bldgs", "faibldg", value=float("nan")),
            f"{props}.land_cover.bldgs.faibldg",
            "value.not_finite",
        ),
        (
            set_value("land_cover", "bldgs", "faibldg", value="wide"),
            f"{props}.land_cover.bldgs.faibldg",
            "value.wrong_type",
        ),
        (set_value("z", value="x"), f"{props}.z", "value.wrong_type"),
    )
    for edit, path, expected in cases:
        doc = _sample()
        edit(doc)

        report = validate_config(doc, forcing="off", mode="dev")
        rules = _rules_at(report, path)

        assert _codes_for(report, path) == {expected}, path
        assert "pydantic_model" in rules, (path, rules)
        assert rules - {"pydantic_model", "schema_completeness"}, (path, rules)


def test_boolean_land_cover_fraction_is_wrong_type_on_every_route() -> None:
    """The model validator's refusal of a boolean ``sfr`` names its type."""
    path = "sites[0].properties.land_cover.paved.sfr"
    doc = _sample()
    _land_cover(doc)["paved"]["sfr"]["value"] = True

    report = validate_config(doc, forcing="off", mode="dev")

    assert _codes_at(report, path, "B") == {"value.wrong_type"}
    assert _codes_at(report, path, "C") == set()
    assert "pydantic_model" in _rules_at(report, path)


def test_malformed_sites_are_wrong_type_on_every_route() -> None:
    """``sites`` that is not a list, or holds a non-mapping, is ``value.wrong_type``."""
    for sites, path in (("x", "sites"), ([3], "sites[0]")):
        doc = _sample()
        doc["sites"] = sites

        report = validate_config(doc, forcing="off", mode="dev")
        rules = _rules_at(report, path)

        assert _codes_for(report, path) == {"value.wrong_type"}, sites
        assert {"site_structure", "pydantic_model"} <= rules, rules


def test_refused_physics_switch_has_one_code_per_value() -> None:
    """Each branch of a switch's type that refuses one value names it alike.

    A number that selects no scheme is ``scheme.unknown_name``; a list or a
    fractional number cannot name a scheme and is ``value.wrong_type``. The
    model check still reports each refusing branch, as before gh#2870, except
    that a whole number is refused before the branches are tried (gh#2913), so
    it is reported once.
    """
    physics = "model.physics"
    cases = (
        ("net_radiation", 999, "scheme.unknown_name", 1),
        ("net_radiation", {"value": 999}, "scheme.unknown_name", 1),
        ("net_radiation", [1], "value.wrong_type", 2),
        ("net_radiation", {"value": [1]}, "value.wrong_type", 2),
        ("stability", 1.5, "value.wrong_type", 2),
        ("stability", {"value": 1.5}, "value.wrong_type", 2),
    )
    from supy.data_model.validation.pipeline.consistency_checks import (  # ruff: ignore[import-outside-top-level]
        validate_phase_c,
    )

    for key, value, expected, n_reports in cases:
        doc = _sample()
        doc["model"]["physics"][key] = value
        path = f"{physics}.{key}"

        raw_phase_c = validate_phase_c(raw_data=copy.deepcopy(doc))
        model_check = [
            issue
            for issue in raw_phase_c.issues
            if issue.yaml_path in {path, f"{path}.value"}
        ]
        assert len(model_check) == n_reports, (key, value, model_check)
        assert {issue.code for issue in model_check} == {expected}, (key, value, model_check)

        report = validate_config(doc, forcing="off", mode="dev")
        assert _codes_for(report, path) == {expected}, (key, value)
        rule = "invalid_field_value" if n_reports == 1 else "pydantic_model"
        assert rule in _rules_at(report, path), (key, value, _rules_at(report, path))


def test_null_conductance_parameter_is_field_missing_on_every_route() -> None:
    """A null ``g_max`` is ``field.missing`` in the block finding too.

    ``g_max`` is read whatever the schemes, so every finding about it, the
    conductance rule's summary of the block included, gives one code.
    """
    doc = _sample()
    doc["sites"][0]["properties"]["conductance"]["g_max"] = {"value": None}
    path = "sites[0].properties.conductance"

    report = validate_config(doc, forcing="off", mode="dev")

    assert _codes_for(report, path, ("conductance_parameters_present",)) == {
        "field.missing"
    }


def test_null_stebbs_capacitance_is_absent_on_every_route() -> None:
    """A null STEBBS capacitance switch is named as an absent field, not a name."""
    doc = _sample()
    stebbs = doc["model"]["physics"].setdefault("stebbs", {})
    stebbs["enabled"] = 1
    stebbs["capacitance"] = None
    path = "model.physics.stebbs.capacitance"

    report = validate_config(doc, forcing="off", mode="dev")
    rules = _rules_at(report, path)

    assert _codes_for(report, path) == {"field.needed_by_scheme"}
    assert "invalid_field_value" in rules, rules


def test_refused_nlayer_is_named_by_its_value_in_the_structure_pass() -> None:
    """The structure pass names a refused ``nlayer`` as the model check does.

    A count above 15 keeps its domain code ``vertical_layers.too_many``; a
    whole number below the range, a non-number and a non-finite value are
    named by the value.
    """
    path = "sites[0].properties.vertical_layers.nlayer"
    cases = (
        (0, "value.out_of_range"),
        ("abc", "value.wrong_type"),
        (2.5, "value.wrong_type"),
        (20, "vertical_layers.too_many"),
    )
    for value, expected in cases:
        doc = _sample()
        doc["model"]["physics"]["net_radiation"] = {"spartacus": {"ldown": "air"}}
        doc["sites"][0]["properties"]["vertical_layers"]["nlayer"] = {"value": value}

        report = validate_config(doc, forcing="off", mode="dev")
        structure = {
            issue.code
            for issue in report.issues
            if issue.rule_id == "vertical_layer_dimensions"
            and issue.yaml_path == path
        }

        assert structure == {expected}, value


def test_unknown_key_holding_nan_is_field_unknown() -> None:
    """An unknown key is ``field.unknown`` whatever value it holds."""
    doc = _sample()
    doc["sites"][0]["properties"]["typo"] = float("nan")
    path = "sites[0].properties.typo"

    report = validate_config(doc, forcing="off", mode="dev")

    assert _codes_for(report, path) == {"field.unknown"}


def test_null_sites_is_absent_on_every_route() -> None:
    """``sites: null`` is an absent field for ``site_structure`` too."""
    doc = _sample()
    doc["sites"] = None

    report = validate_config(doc, forcing="off", mode="dev")
    rules = _rules_at(report, "sites")

    assert _codes_for(report, "sites") == {"field.missing"}
    assert {"site_structure", "pydantic_model"} <= rules, rules


def test_older_schema_problem_code_follows_the_failing_keyword(tmp_path) -> None:
    """A type error whose value quotes ``required`` is still ``value.wrong_type``."""
    import json

    from click.testing import CliRunner

    from supy.cmd.validate_config import cli as validate_cli

    path = tmp_path / "older_type.yml"
    path.write_text("sites: required\n", encoding="utf-8")

    result = CliRunner().invoke(
        validate_cli,
        ["--dry-run", "--schema-version", "2026.5", "--format", "json", str(path)],
    )
    findings = json.loads(result.stdout)["data"]["files"][0]["findings"]
    sites = [f for f in findings if f.get("yaml_path") == "sites"]

    assert sites, findings
    assert {f["code"] for f in sites} == {"value.wrong_type"}, sites


def test_empty_setting_under_a_known_scheme_is_absent_not_unknown() -> None:
    """``{narp: null}`` names a known scheme with an empty body.

    The body's missing setting is an absent field and a body that is not a
    mapping is ``value.wrong_type``; only a token the scheme does not know is
    ``scheme.unknown_name``.
    """
    cases = (
        ("net_radiation", {"narp": None}, "field.needed_by_scheme"),
        ("net_radiation", {"narp": {"ldown": None}}, "field.needed_by_scheme"),
        ("net_radiation", {"narp": [1]}, "value.wrong_type"),
        ("storage_heat", {"ohm": "x"}, "value.wrong_type"),
        ("net_radiation", {"narp": {"ldown": "bogus"}}, "scheme.unknown_name"),
    )
    for key, body, expected in cases:
        doc = _sample()
        doc["model"]["physics"][key] = body

        report = validate_config(doc, forcing="off", mode="dev")
        codes = {
            issue.code
            for issue in report.issues
            if issue.rule_id == "invalid_field_value"
            and issue.yaml_path == f"model.physics.{key}"
        }

        assert codes == {expected}, (key, body, codes)


def test_null_site_entry_is_field_missing() -> None:
    """An entry of the always-read ``sites`` list left null is ``field.missing``."""
    doc = _sample()
    doc["sites"] = [None]

    report = validate_config(doc, forcing="off", mode="dev")

    assert _codes_for(report, "sites[0]") == {"field.missing"}


def test_integer_too_large_for_a_float_is_not_finite_on_every_route() -> None:
    """``lat: 10**400`` is ``value.not_finite`` from the catalogue and the model."""
    doc = _sample()
    doc["sites"][0]["properties"]["lat"] = {"value": 10**400}
    path = "sites[0].properties.lat"

    report = validate_config(doc, forcing="off", mode="dev")

    assert _codes_for(report, path) == {"value.not_finite"}


def test_spartacus_geometry_gives_distinct_codes_per_problem_kind() -> None:
    """SPARTACUS geometry violations on one path carry distinct problem codes."""
    doc = _sample()
    doc["model"]["physics"]["net_radiation"] = {"spartacus": {"ldown": "air"}}
    props = doc["sites"][0]["properties"]
    vl = props["vertical_layers"]
    vl["building_frac"] = {"value": [0.9, 0.9, 0.0]}
    vl["veg_frac"] = {"value": [0.0, 0.2, 0.0]}
    props["land_cover"]["bldgs"]["bldgh"] = {"value": 500.0}

    report = validate_config(doc, forcing="off", mode="dev")
    veg_codes = {
        issue.code
        for issue in report.issues
        if issue.rule_id == "spartacus_geometry"
        and issue.yaml_path == "sites[0].properties.vertical_layers.veg_frac"
    }
    bldg_codes = {
        issue.code
        for issue in report.issues
        if issue.rule_id == "spartacus_geometry"
        and issue.yaml_path == "sites[0].properties.land_cover.bldgs.bldgh"
    }

    assert {"spartacus.fraction_sum", "spartacus.ground_veg_missing"} <= veg_codes, (
        veg_codes
    )
    assert bldg_codes == {"spartacus.height_exceeds_domain"}, bldg_codes

    # Also check vegetation above canopy top carries its own distinct code.
    canopy_doc = _sample()
    canopy_doc["model"]["physics"]["net_radiation"] = {"spartacus": {"ldown": "air"}}
    cprops = canopy_doc["sites"][0]["properties"]
    cprops["vertical_layers"]["height"] = {"value": [0.0, 10.0, 20.0, 30.0]}
    cprops["vertical_layers"]["veg_frac"] = {"value": [0.1, 0.1, 0.1]}
    cprops["land_cover"]["dectr"]["height_deciduous_tree"] = {"value": 5.0}
    cprops["land_cover"]["evetr"]["height_evergreen_tree"] = {"value": 5.0}

    canopy_report = validate_config(canopy_doc, forcing="off", mode="dev")
    canopy_codes = {
        issue.code
        for issue in canopy_report.issues
        if issue.rule_id == "spartacus_geometry"
        and issue.yaml_path == "sites[0].properties.vertical_layers.veg_frac"
    }
    assert "spartacus.veg_above_canopy" in canopy_codes, canopy_codes


def test_older_schema_errors_distinguish_schema_keywords(tmp_path) -> None:
    """Older-schema checks distinguish unknown keys, bounds, schemes and wrong types."""
    import json

    from click.testing import CliRunner

    from supy.cmd.validate_config import cli as validate_cli

    path = tmp_path / "older_keywords.yml"
    path.write_text(
        "model:\n"
        "  physics:\n"
        "    net_radiation:\n"
        "      value: 3\n"
        "      bogus_key: 1\n"
        "    storage_heat: 9999\n"
        "    emissions:\n"
        "      value: 999\n"
        "    water_use: [1]\n"
        "    snow_use:\n"
        "      value: [1]\n"
        "    stability: 1.5\n"
        "    surface_conductance:\n"
        "      value: 1.5\n"
        "    roughness_length_heat:\n"
        "      value: {}\n"
        "    roughness_sublayer:\n"
        "      value: 999.0\n"
        "    soil_moisture: 999.0\n"
        "    roughness_length_momentum: {}\n"
        "sites: []\n",
        encoding="utf-8",
    )

    result = CliRunner().invoke(
        validate_cli,
        ["--dry-run", "--schema-version", "2026.5", "--format", "json", str(path)],
    )
    assert result.exit_code == 1, result.output
    envelope = json.loads(result.stdout)
    findings = envelope["data"]["files"][0]["findings"]
    by_path = {f["yaml_path"]: f["code"] for f in findings}

    expected = {
        "model -> physics -> net_radiation": "field.unknown",
        "model -> physics -> storage_heat": "scheme.unknown_name",
        "model -> physics -> emissions": "scheme.unknown_name",
        "model -> physics -> water_use": "value.wrong_type",
        "model -> physics -> snow_use": "value.wrong_type",
        "model -> physics -> stability": "value.wrong_type",
        "model -> physics -> surface_conductance": "value.wrong_type",
        "model -> physics -> roughness_length_heat": "value.wrong_type",
        "model -> physics -> roughness_sublayer": "scheme.unknown_name",
        "model -> physics -> soil_moisture": "scheme.unknown_name",
        "model -> physics -> roughness_length_momentum": "field.missing",
        "sites": "value.out_of_range",
    }
    for yaml_path, code in expected.items():
        assert by_path.get(yaml_path) == code, (yaml_path, by_path)

    # Integer envelope code_name stays INVALID_VALUE for non-required/non-type errors.
    by_error_path = {e.get("schema_path"): e for e in envelope["errors"]}
    for yaml_path, code in expected.items():
        assert by_error_path[yaml_path]["issue_code"] == code, (
            yaml_path,
            by_error_path[yaml_path],
        )
        assert by_error_path[yaml_path]["code_name"] == "INVALID_VALUE", (
            yaml_path,
            by_error_path[yaml_path],
        )


# --- PR 2: Frozen PROBLEM_CODES registry and scoped AST guard (gh#2870) ---


def test_problem_codes_table_is_frozen_unique_formatted_and_ascii() -> None:
    """``PROBLEM_CODES`` is immutable, unique in source, formatted and ASCII-only."""
    assert isinstance(PROBLEM_CODES, MappingProxyType)
    assert len(PROBLEM_CODES) >= 85
    with pytest.raises(TypeError):
        PROBLEM_CODES["value.new_code"] = "cannot mutate"  # type: ignore[index]

    # Source-level duplicate-key check before Python collapses dict keys.
    src_path = (
        Path(__file__).resolve().parents[2]
        / "src"
        / "supy"
        / "data_model"
        / "validation"
        / "problem_codes.py"
    )
    tree = ast.parse(src_path.read_text(encoding="utf-8"), filename=str(src_path))
    source_keys: list[str] = []
    for node in ast.walk(tree):
        if (
            isinstance(node, ast.AnnAssign)
            and isinstance(node.target, ast.Name)
            and node.target.id == "PROBLEM_CODES"
            and isinstance(node.value, ast.Call)
        ):
            dict_arg = node.value.args[0]
            assert isinstance(dict_arg, ast.Dict)
            for key_node in dict_arg.keys:
                assert isinstance(key_node, ast.Constant) and isinstance(
                    key_node.value, str
                )
                source_keys.append(key_node.value)
    assert source_keys, "Failed to locate PROBLEM_CODES literal in source"
    assert len(source_keys) == len(set(source_keys)), (
        "Duplicate keys found in PROBLEM_CODES source literal"
    )
    assert set(source_keys) == set(PROBLEM_CODES)

    for code, desc in PROBLEM_CODES.items():
        assert is_problem_code(code), f"Malformed code {code!r}"
        assert is_known_problem_code(code), f"Known-code helper rejected {code!r}"
        assert isinstance(desc, str) and desc.strip() == desc and len(desc) >= 10, (
            code,
            desc,
        )
        assert desc.isascii(), f"Non-ASCII description for {code!r}: {desc!r}"

    assert not is_known_problem_code("unregistered.code")
    assert not is_known_problem_code("VALUE.INVALID")
    assert not is_known_problem_code("")
    assert not is_known_problem_code(None)

    for const in (
        *ABSENT_FIELD_CODES,
        RULE_FAILED,
        CHECK_PASSED,
        INTERNAL_ERROR,
        *PARSE_FAILURE_CODES,
    ):
        assert const in PROBLEM_CODES, const


def test_issue_and_validation_result_reject_unregistered_problem_codes() -> None:
    """``Issue`` and ``ValidationResult`` refuse unregistered codes at init and mutation."""
    with pytest.raises(ValueError, match="Unknown problem code"):
        Issue(
            phase="B",
            severity="ERROR",
            code="made_up.not_registered",
            message="example",
        )
    with pytest.raises(ValueError, match="Unknown problem code"):
        ValidationResult(
            status="ERROR",
            category="SITE",
            parameter="lat",
            message="example",
            code="made_up.not_registered",
        )

    issue = Issue(
        phase="B",
        severity="ERROR",
        code="value.invalid",
        message="example",
    )
    with pytest.raises(ValueError, match="Unknown problem code"):
        issue.code = "made_up.after_init"
    issue.message = "updated message"
    assert issue.message == "updated message"

    res = ValidationResult(
        status="ERROR",
        category="SITE",
        parameter="lat",
        message="example",
        code="value.invalid",
    )
    with pytest.raises(ValueError, match="Unknown problem code"):
        res.code = "made_up.after_init"


_PRODUCER_CALLS = frozenset({
    "Issue",
    "ValidationResult",
    "RuleFinding",
    "InvariantViolation",
    "AdvisoryFinding",
    "ScienceSuggestion",
    "ScientificAdjustment",
    "InvalidFieldValue",
    "Finding",
    "PlannedAdjustment",
    "_control_result",
    "_make_restart_issue",
    "_restart_error_result",
    "_error",
    "_warning",
})
_POSITIONAL_CODE_INDEX = {
    "InvariantViolation": 0,
    "PlannedAdjustment": 1,
    "ScienceSuggestion": 1,
    "ScientificAdjustment": 1,
    "Issue": 2,
    "RuleFinding": 2,
    "Finding": 2,
    "AdvisoryFinding": 4,
    "ValidationResult": 8,
    "_make_restart_issue": 0,
    "_restart_error_result": 0,
    "_error": 2,
    "_warning": 3,
}
_SCOPED_HELPER_CODE_INDEX = {
    ("data_model/validation/catalogue/emissions_rules.py", "_result"): 3,
    ("data_model/validation/catalogue/engine_contract_rules.py", "_result"): None,
    ("data_model/validation/catalogue/stebbs_rules.py", "_findings"): 2,
    ("data_model/validation/rules/land_cover_kernels.py", "_add"): 1,
    ("data_model/validation/rules/land_cover_kernels.py", "_drainage_issue"): 3,
    ("data_model/validation/rules/spartacus_ehc_kernels.py", "add"): None,
    ("data_model/validation/rules/spartacus_ehc_kernels.py", "_add"): 6,
}
_SCOPED_TUPLE_ARG_HELPERS = {
    ("data_model/validation/catalogue/snow_rules.py", "_findings"): 2,
}
_CODE_RETURNING_FUNCS = frozenset({
    "pydantic_problem_code",
    "absent_field_code",
    "scalar_value_code",
    "switch_value_code",
    "boolean_value_code",
    "_count_code",
    "_older_schema_error_problem",
    "_scheme_body_code",
    "validation_error_code",
    "_plain_error_code",
})
_CONST_NAME_TO_CODE = {
    "FIELD_MISSING": "field.missing",
    "FIELD_NEEDED_BY_SCHEME": "field.needed_by_scheme",
    "RULE_FAILED": "validator.rule_failed",
    "CHECK_PASSED": "validator.check_passed",
    "INTERNAL_ERROR": "validator.internal_error",
}
_DICT_ADAPTER_FILES = frozenset({
    "cmd/validate_config.py",
    "data_model/core/config.py",
    "data_model/validation/rules/emissions.py",
    "data_model/validation/rules/engine_contract_kernels.py",
    "data_model/validation/rules/land_cover_kernels.py",
    "data_model/validation/rules/spartacus_ehc_kernels.py",
})
_FINDING_DICT_SIBLING_KEYS = frozenset({
    "error_text",
    "fix",
    "message",
    "param",
    "path",
    "rule_id",
    "severity",
})
_TUPLE_APPEND_SLOT0_FILES = frozenset({
    "data_model/validation/catalogue/emissions_rules.py",
    "data_model/validation/rules/emissions.py",
    "data_model/validation/rules/snow_kernels.py",
    "data_model/validation/rules/spartacus_ehc_kernels.py",
})
_TUPLE_RETURN_SLOT0_FUNCS = frozenset({
    ("data_model/validation/rules/spartacus_ehc_kernels.py", "_scalar_error"),
    ("data_model/validation/rules/spartacus_ehc_kernels.py", "_list_errors"),
    ("data_model/validation/catalogue/emissions_rules.py", "_diurnal_finiteness"),
})
_TUPLE_YIELD_SLOT2_FILES = frozenset({
    "data_model/validation/catalogue/emissions_rules.py",
})
_CLASS_CODE_ATTR_FILES = frozenset({
    "data_model/core/field_errors.py",
})


def _call_name(call: ast.Call) -> str | None:
    if isinstance(call.func, ast.Name):
        return call.func.id
    if isinstance(call.func, ast.Attribute):
        return call.func.attr
    return None


def _extract_code_literals(
    expr: ast.AST, local_bindings: dict[str, set[str]]
) -> list[str]:
    if isinstance(expr, ast.Constant) and isinstance(expr.value, str):
        return [expr.value]
    if isinstance(expr, ast.Name):
        if expr.id in _CONST_NAME_TO_CODE:
            return [_CONST_NAME_TO_CODE[expr.id]]
        return sorted(local_bindings.get(expr.id, ()))
    if isinstance(expr, ast.IfExp):
        return _extract_code_literals(expr.body, local_bindings) + (
            _extract_code_literals(expr.orelse, local_bindings)
        )
    if isinstance(expr, ast.BoolOp):
        return [
            lit
            for val in expr.values
            for lit in _extract_code_literals(val, local_bindings)
        ]
    return []


def _iter_scope_nodes(scope: ast.AST):
    """Yield AST nodes in *scope* without descending into nested defs or classes."""
    stack = list(ast.iter_child_nodes(scope))
    while stack:
        node = stack.pop()
        if isinstance(node, (ast.FunctionDef, ast.AsyncFunctionDef, ast.ClassDef)):
            continue
        yield node
        stack.extend(ast.iter_child_nodes(node))


def _bind_scalar_assignments(
    nodes: list[ast.AST], bindings: dict[str, set[str]]
) -> None:
    for sub in nodes:
        if isinstance(sub, ast.Assign):
            vals = _extract_code_literals(sub.value, bindings)
            for tgt in sub.targets:
                if vals and isinstance(tgt, ast.Name):
                    bindings.setdefault(tgt.id, set()).update(vals)
        elif (
            isinstance(sub, ast.AnnAssign)
            and sub.value is not None
            and isinstance(sub.target, ast.Name)
        ):
            vals = _extract_code_literals(sub.value, bindings)
            if vals:
                bindings.setdefault(sub.target.id, set()).update(vals)


def _record_tuple_assignment(
    name: str,
    value: ast.Tuple | ast.List,
    bindings: dict[str, set[str]],
    tuple_bindings: dict[str, dict[int, set[str]]],
    seq_tuple_bindings: dict[str, dict[int, set[str]]],
) -> None:
    if isinstance(value, ast.Tuple):
        for idx, elt in enumerate(value.elts):
            vals = _extract_code_literals(elt, bindings)
            if vals:
                tuple_bindings.setdefault(name, {}).setdefault(idx, set()).update(vals)
    if value.elts and all(isinstance(elt, ast.Tuple) for elt in value.elts):
        for row in value.elts:
            assert isinstance(row, ast.Tuple)
            for idx, cell in enumerate(row.elts):
                vals = _extract_code_literals(cell, bindings)
                if vals:
                    seq_tuple_bindings.setdefault(name, {}).setdefault(
                        idx, set()
                    ).update(vals)


def _bind_unpacked_slots(
    target: ast.Tuple,
    slot_map: dict[int, set[str]] | None,
    bindings: dict[str, set[str]],
) -> None:
    if not slot_map:
        return
    for idx, elt in enumerate(target.elts):
        if isinstance(elt, ast.Name) and idx in slot_map:
            bindings.setdefault(elt.id, set()).update(slot_map[idx])


def _collect_local_bindings(
    scope: ast.AST, inherited: dict[str, set[str]] | None = None
) -> dict[str, set[str]]:
    bindings: dict[str, set[str]] = {
        k: set(v) for k, v in (inherited or {}).items()
    }
    tuple_bindings: dict[str, dict[int, set[str]]] = {}
    seq_tuple_bindings: dict[str, dict[int, set[str]]] = {}
    nodes = list(_iter_scope_nodes(scope))

    _bind_scalar_assignments(nodes, bindings)

    for sub in nodes:
        if isinstance(sub, ast.Assign) and isinstance(sub.value, (ast.Tuple, ast.List)):
            for tgt in sub.targets:
                if isinstance(tgt, ast.Name):
                    _record_tuple_assignment(
                        tgt.id, sub.value, bindings, tuple_bindings, seq_tuple_bindings
                    )

    for sub in nodes:
        if isinstance(sub, ast.Assign) and isinstance(sub.value, ast.Name):
            slot_map = tuple_bindings.get(sub.value.id)
            for tgt in sub.targets:
                if isinstance(tgt, ast.Tuple):
                    _bind_unpacked_slots(tgt, slot_map, bindings)
        elif (
            isinstance(sub, (ast.For, ast.comprehension))
            and isinstance(sub.target, ast.Tuple)
            and isinstance(sub.iter, ast.Name)
        ):
            _bind_unpacked_slots(
                sub.target, seq_tuple_bindings.get(sub.iter.id), bindings
            )

    return bindings


def _record_code_expr(
    expr: ast.AST,
    rel: str,
    lineno: int,
    bindings: dict[str, set[str]],
    unregistered: list[tuple[str, int, str]],
    emitted: set[str],
) -> None:
    for lit in _extract_code_literals(expr, bindings):
        if lit in PROBLEM_CODES:
            emitted.add(lit)
        else:
            unregistered.append((rel, lineno, lit))


def _record_tuple_slot0(
    expr: ast.AST,
    rel: str,
    lineno: int,
    bindings: dict[str, set[str]],
    unregistered: list[tuple[str, int, str]],
    emitted: set[str],
) -> None:
    if isinstance(expr, ast.Tuple) and len(expr.elts) == 2:
        _record_code_expr(expr.elts[0], rel, lineno, bindings, unregistered, emitted)
    elif isinstance(expr, ast.List):
        for elt in expr.elts:
            if isinstance(elt, ast.Tuple) and len(elt.elts) == 2:
                _record_code_expr(
                    elt.elts[0], rel, lineno, bindings, unregistered, emitted
                )
    elif isinstance(expr, (ast.ListComp, ast.GeneratorExp)) and isinstance(
        expr.elt, ast.Tuple
    ):
        if len(expr.elt.elts) == 2:
            _record_code_expr(
                expr.elt.elts[0], rel, lineno, bindings, unregistered, emitted
            )
    elif isinstance(expr, ast.IfExp):
        _record_tuple_slot0(expr.body, rel, lineno, bindings, unregistered, emitted)
        _record_tuple_slot0(expr.orelse, rel, lineno, bindings, unregistered, emitted)


def _scan_function_returns(
    fn_node: ast.FunctionDef | ast.AsyncFunctionDef,
    rel: str,
    fn_bindings: dict[str, set[str]],
    unregistered: list[tuple[str, int, str]],
    emitted: set[str],
) -> None:
    if fn_node.name in _CODE_RETURNING_FUNCS:
        for sub in _iter_scope_nodes(fn_node):
            if isinstance(sub, ast.Return) and sub.value is not None:
                _record_code_expr(
                    sub.value, rel, sub.lineno, fn_bindings, unregistered, emitted
                )
    if (rel, fn_node.name) in _TUPLE_RETURN_SLOT0_FUNCS:
        for sub in _iter_scope_nodes(fn_node):
            if isinstance(sub, ast.Return) and sub.value is not None:
                _record_tuple_slot0(
                    sub.value, rel, sub.lineno, fn_bindings, unregistered, emitted
                )
    if rel in _TUPLE_YIELD_SLOT2_FILES:
        for sub in _iter_scope_nodes(fn_node):
            if (
                isinstance(sub, ast.Yield)
                and isinstance(sub.value, ast.Tuple)
                and len(sub.value.elts) == 3
            ):
                _record_code_expr(
                    sub.value.elts[2],
                    rel,
                    sub.lineno,
                    fn_bindings,
                    unregistered,
                    emitted,
                )


def _record_keyword_code(
    call: ast.Call,
    rel: str,
    bindings: dict[str, set[str]],
    unregistered: list[tuple[str, int, str]],
    emitted: set[str],
    *,
    kw_name: str = "code",
) -> None:
    for kw in call.keywords:
        if kw.arg == kw_name:
            _record_code_expr(
                kw.value, rel, call.lineno, bindings, unregistered, emitted
            )


def _is_errors_tuple_call(call: ast.Call, fn: str | None, rel: str) -> bool:
    if fn not in {"append", "extend"} or rel not in _TUPLE_APPEND_SLOT0_FILES:
        return False
    return (
        isinstance(call.func, ast.Attribute)
        and isinstance(call.func.value, ast.Name)
        and call.func.value.id == "errors"
        and len(call.args) == 1
    )


def _scan_call_node(
    call: ast.Call,
    rel: str,
    bindings: dict[str, set[str]],
    unregistered: list[tuple[str, int, str]],
    emitted: set[str],
) -> None:
    fn = _call_name(call)
    if fn in _PRODUCER_CALLS:
        _record_keyword_code(call, rel, bindings, unregistered, emitted)
        pos_idx = _POSITIONAL_CODE_INDEX.get(fn)
        if pos_idx is not None and len(call.args) > pos_idx:
            _record_code_expr(
                call.args[pos_idx], rel, call.lineno, bindings, unregistered, emitted
            )
        return
    if fn is not None and isinstance(call.func, ast.Name) and (rel, fn) in _SCOPED_HELPER_CODE_INDEX:
        _record_keyword_code(call, rel, bindings, unregistered, emitted)
        pos_idx = _SCOPED_HELPER_CODE_INDEX[rel, fn]
        if pos_idx is not None and len(call.args) > pos_idx:
            _record_code_expr(
                call.args[pos_idx], rel, call.lineno, bindings, unregistered, emitted
            )
        return
    if fn is not None and isinstance(call.func, ast.Name) and (rel, fn) in _SCOPED_TUPLE_ARG_HELPERS:
        pos_idx = _SCOPED_TUPLE_ARG_HELPERS[rel, fn]
        if len(call.args) > pos_idx:
            _record_tuple_slot0(
                call.args[pos_idx], rel, call.lineno, bindings, unregistered, emitted
            )
        for kw in call.keywords:
            if kw.arg == "errors":
                _record_tuple_slot0(
                    kw.value, rel, call.lineno, bindings, unregistered, emitted
                )
        return
    if _is_errors_tuple_call(call, fn, rel):
        _record_tuple_slot0(
            call.args[0], rel, call.lineno, bindings, unregistered, emitted
        )
        return
    if fn == "_emit_pipeline_startup_error":
        _record_keyword_code(
            call, rel, bindings, unregistered, emitted, kw_name="issue_code"
        )


def _scan_finding_dict(
    node: ast.Dict,
    rel: str,
    bindings: dict[str, set[str]],
    unregistered: list[tuple[str, int, str]],
    emitted: set[str],
) -> None:
    """Record ``code`` / ``issue_code`` only in finding-shaped dictionaries."""
    const_keys = {
        k.value for k in node.keys if isinstance(k, ast.Constant) and isinstance(k.value, str)
    }
    if not (const_keys & _FINDING_DICT_SIBLING_KEYS):
        return
    for k, v in zip(node.keys, node.values):
        if isinstance(k, ast.Constant) and k.value in {"code", "issue_code"}:
            _record_code_expr(v, rel, node.lineno, bindings, unregistered, emitted)


def _scan_class_code_attrs(
    cls_node: ast.ClassDef,
    rel: str,
    bindings: dict[str, set[str]],
    unregistered: list[tuple[str, int, str]],
    emitted: set[str],
) -> None:
    if rel not in _CLASS_CODE_ATTR_FILES:
        return
    for stmt in cls_node.body:
        is_ann_code = (
            isinstance(stmt, ast.AnnAssign)
            and isinstance(stmt.target, ast.Name)
            and stmt.target.id == "code"
            and stmt.value is not None
        )
        is_assign_code = isinstance(stmt, ast.Assign) and any(
            isinstance(t, ast.Name) and t.id == "code" for t in stmt.targets
        )
        if (is_ann_code or is_assign_code) and stmt.value is not None:
            _record_code_expr(
                stmt.value, rel, stmt.lineno, bindings, unregistered, emitted
            )


def _scan_validator_source_codes(
    source_text: str, rel: str
) -> tuple[list[tuple[str, int, str]], set[str]]:
    """Return ``(unregistered_hits, emitted_codes)`` from verified emission sites in *source_text*.

    Resolves local variable, tuple, and unpacked-tuple bindings alongside
    imported problem-code constants, inspects producer keyword and positional
    code arguments (including local forwarding helpers), known finding-adapter
    dict keys (``code`` and ``issue_code``), ``suffix_codes``, exception
    default ``code`` class attributes, and code-returning helpers. Comparisons
    such as ``issue.code == "foo.bar"`` are deliberately NOT treated as
    emissions.
    """
    tree = ast.parse(source_text, filename=rel)
    unregistered: list[tuple[str, int, str]] = []
    emitted: set[str] = set()

    def _walk_scope(
        node: ast.AST, bindings: dict[str, set[str]], *, in_function: bool = False
    ) -> None:
        for child in ast.iter_child_nodes(node):
            if isinstance(child, (ast.FunctionDef, ast.AsyncFunctionDef)):
                fn_bindings = _collect_local_bindings(child, inherited=bindings)
                _scan_function_returns(child, rel, fn_bindings, unregistered, emitted)
                _walk_scope(child, fn_bindings, in_function=True)
                continue
            if isinstance(child, ast.ClassDef):
                _scan_class_code_attrs(child, rel, bindings, unregistered, emitted)
                cls_bindings = _collect_local_bindings(child, inherited=bindings)
                _walk_scope(child, cls_bindings, in_function=in_function)
                continue
            if isinstance(child, ast.Call):
                _scan_call_node(child, rel, bindings, unregistered, emitted)
            elif isinstance(child, ast.Dict) and in_function and rel in _DICT_ADAPTER_FILES:
                _scan_finding_dict(child, rel, bindings, unregistered, emitted)
            elif (
                isinstance(child, ast.Assign)
                and rel == "data_model/validation/engine.py"
                and any(
                    isinstance(t, ast.Name) and t.id == "suffix_codes"
                    for t in child.targets
                )
                and isinstance(child.value, ast.Dict)
            ):
                for v in child.value.values:
                    _record_code_expr(
                        v, rel, child.lineno, bindings, unregistered, emitted
                    )
            _walk_scope(child, bindings, in_function=in_function)

    _walk_scope(tree, _collect_local_bindings(tree))
    return unregistered, emitted


def test_scoped_ast_guard_all_validator_codes_registered_and_no_orphans() -> None:
    """Every validator producer code in source is in ``PROBLEM_CODES``, with zero orphans."""
    supy_root = Path(__file__).resolve().parents[2] / "src" / "supy"
    targets = [
        supy_root / "data_model" / "validation",
        supy_root / "data_model" / "core",
        supy_root / "cmd" / "validate_config.py",
    ]

    unregistered: list[tuple[str, int, str]] = []
    emitted_in_src: set[str] = set()

    for target in targets:
        py_files = [target] if target.is_file() else sorted(target.rglob("*.py"))
        for py_file in py_files:
            rel = py_file.relative_to(supy_root).as_posix()
            if rel == "data_model/validation/problem_codes.py":
                continue
            bad, emitted = _scan_validator_source_codes(
                py_file.read_text(encoding="utf-8"), rel
            )
            unregistered.extend(bad)
            emitted_in_src.update(emitted)

    assert unregistered == [], f"Unregistered validator codes in source: {unregistered}"

    orphans = sorted(set(PROBLEM_CODES) - emitted_in_src)
    assert orphans == [], f"Orphan PROBLEM_CODES entries never emitted in src: {orphans}"


def test_ast_guard_negative_patterns_and_comparison_exclusion() -> None:
    """AST guard catches unregistered locals/positionals/dicts/kernels and ignores consumers."""
    snippet_bad = (
        'def f():\n'
        '    problem = "bogus.local_var"\n'
        '    d = {"issue_code": problem, "rule_id": "r"}\n'
        '    x = Finding("p", "m", "bogus.positional")\n'
        '    v = InvariantViolation("bogus.invariant", "CAT", "p", "m")\n'
        '    a = AdvisoryFinding("WARNING", "CAT", "p", "m", "bogus.advisory")\n'
        '    p = PlannedAdjustment("p", "bogus.planned")\n'
        '    s = ScienceSuggestion("p", "bogus.suggestion")\n'
        '    adj = ScientificAdjustment("p", "bogus.adjustment")\n'
        '    r = ValidationResult("ERROR", "CAT", "p", 0, 1, "m", None, False, "bogus.result")\n'
        '    _emit_pipeline_startup_error("msg", issue_code="bogus.startup_kw")\n'
        '    return d, x, v, a, p, s, adj, r\n'
    )
    bad, _ = _scan_validator_source_codes(snippet_bad, "cmd/validate_config.py")
    bad_codes = {code for _, _, code in bad}
    assert {
        "bogus.local_var",
        "bogus.positional",
        "bogus.invariant",
        "bogus.advisory",
        "bogus.planned",
        "bogus.suggestion",
        "bogus.adjustment",
        "bogus.result",
        "bogus.startup_kw",
    } <= bad_codes

    snippet_snow_bad = (
        'def check_snow():\n'
        '    errors = []\n'
        '    errors.append(("bogus.snow_order", "min >= max"))\n'
        '    return errors\n'
    )
    bad_snow, _ = _scan_validator_source_codes(
        snippet_snow_bad, "data_model/validation/rules/snow_kernels.py"
    )
    assert any(code == "bogus.snow_order" for _, _, code in bad_snow)

    snippet_consumer_only = (
        'DISPLAY_LOOKUP = {"warning": {"code": "forcing.runtime_warning"}}\n'
        'def g(issue):\n'
        '    local_lookup = {"warning": {"code": "forcing.runtime_warning"}}\n'
        '    unused_pair = ("forcing.runtime_warning", "note")\n'
        '    code, _ = unused_pair\n'
        '    _emit_pipeline_startup_error("forcing.runtime_warning", code="invalid_input_file")\n'
        '    if issue.code == "forcing.runtime_warning" or code == "forcing.runtime_warning":\n'
        '        return bool(local_lookup)\n'
        '    return issue.code == "forcing.runtime_warning"\n'
    )
    for rel in (
        "cmd/validate_config.py",
        "data_model/validation/engine.py",
        "data_model/validation/rules/snow_kernels.py",
        "data_model/validation/rules/spartacus_ehc_kernels.py",
    ):
        bad_cmp, emitted_cmp = _scan_validator_source_codes(snippet_consumer_only, rel)
        assert bad_cmp == []
        assert "forcing.runtime_warning" not in emitted_cmp


def test_ast_guard_spartacus_and_unpacking_patterns() -> None:
    """AST guard catches SPARTACUS helpers, forwarding functions, adapter dicts, and unpacking."""
    bad_unpack, _ = _scan_validator_source_codes(
        'def layer_inputs(flag):\n'
        '    error = None\n'
        '    if flag:\n'
        '        error = ("bogus.spartacus_unpack", "must be 5")\n'
        '    if error:\n'
        '        code, detail = error\n'
        '        return [Finding("p", detail, code)]\n'
        '    return []\n',
        "data_model/validation/rules/spartacus_ehc_kernels.py",
    )
    assert any(code == "bogus.spartacus_unpack" for _, _, code in bad_unpack)

    bad_helpers, _ = _scan_validator_source_codes(
        'def dimensions():\n'
        '    add("building_frac", "msg", code="bogus.spartacus_add")\n'
        '    _add(0, "s", "l", "p", "d", "f", "bogus.spartacus_thermal")\n'
        '    return [{"error_text": "e", "code": "bogus.spartacus_dict"}]\n',
        "data_model/validation/rules/spartacus_ehc_kernels.py",
    )
    assert {
        "bogus.spartacus_add",
        "bogus.spartacus_thermal",
        "bogus.spartacus_dict",
    } <= {code for _, _, code in bad_helpers}

    bad_em_res, _ = _scan_validator_source_codes(
        'def r(site):\n    return _result(site, "p", "m", "bogus.emissions_result")\n',
        "data_model/validation/catalogue/emissions_rules.py",
    )
    assert any(code == "bogus.emissions_result" for _, _, code in bad_em_res)

    bad_ec_res, _ = _scan_validator_source_codes(
        'def r(site):\n    return _result(site, parameter="p", path="p", message="m", fix="f", category="C", code="bogus.ec_result")\n',
        "data_model/validation/catalogue/engine_contract_rules.py",
    )
    assert any(code == "bogus.ec_result" for _, _, code in bad_ec_res)

    bad_snow_findings, _ = _scan_validator_source_codes(
        'def s(site, xs):\n'
        '    a = _findings(site, "snow", [("bogus.snow_list", "m")])\n'
        '    b = _findings(site, "snow", [("bogus.snow_comp", "m") for _ in xs])\n'
        '    return a + b\n',
        "data_model/validation/catalogue/snow_rules.py",
    )
    bad_snow_codes = {code for _, _, code in bad_snow_findings}
    assert {"bogus.snow_list", "bogus.snow_comp"} <= bad_snow_codes

    bad_drain, _ = _scan_validator_source_codes(
        'def d():\n    return _drainage_issue("p", "f", "m", "bogus.drainage")\n',
        "data_model/validation/rules/land_cover_kernels.py",
    )
    assert any(code == "bogus.drainage" for _, _, code in bad_drain)

    for rel, code_name in (
        ("data_model/validation/rules/engine_contract_kernels.py", "bogus.ec_dict"),
        ("data_model/validation/rules/emissions.py", "bogus.em_dict"),
    ):
        bad_dict, _ = _scan_validator_source_codes(
            f'def make():\n    return {{"error_text": "e", "code": "{code_name}"}}\n',
            rel,
        )
        assert any(code == code_name for _, _, code in bad_dict)

    snippet_seq_unpack = (
        'def check_reqs():\n'
        '    requirements = ((False, "bogus.req_unpack", "p", "path", "need", "fix"),)\n'
        '    return [\n'
        '        InvariantViolation(code=code, category="C", parameter=p, path=path, message=need)\n'
        '        for ok, code, p, path, need, _ in requirements\n'
        '        if not ok\n'
        '    ]\n'
    )
    bad_seq, _ = _scan_validator_source_codes(
        snippet_seq_unpack, "data_model/validation/rules/hard_invariants.py"
    )
    assert any(code == "bogus.req_unpack" for _, _, code in bad_seq)

    snippet_field_error = (
        'class CustomError(ValueError):\n'
        '    code: str = "bogus.exception_code"\n'
    )
    bad_exc, _ = _scan_validator_source_codes(
        snippet_field_error, "data_model/core/field_errors.py"
    )
    assert any(code == "bogus.exception_code" for _, _, code in bad_exc)


def test_serialised_findings_and_cli_json_use_registered_codes_without_rule_crashes(
    tmp_path,
) -> None:
    """Final serialised findings and CLI JSON only emit registered codes and zero crashes."""
    doc = _sample()
    doc["sites"][0]["properties"]["lat"] = None
    doc["sites"][0]["properties"]["land_cover"]["paved"]["sfr"]["value"] = 0.9
    doc["sites"][0]["properties"]["bogus_field"] = 123

    report = validate_config(doc, forcing="off", continue_on_error=True)
    serialised = report.to_dict()["findings"]
    assert serialised
    for finding in serialised:
        assert finding["code"] in PROBLEM_CODES, finding
        assert finding["code"] != RULE_FAILED, finding

    cfg_path = tmp_path / "multi_fault.yml"
    cfg_path.write_text(
        yaml.safe_dump(doc, default_flow_style=False, sort_keys=False),
        encoding="utf-8",
    )
    res = CliRunner().invoke(
        validate_cli,
        ["--dry-run", "--format", "json", "--forcing", "off", str(cfg_path)],
    )
    assert res.exit_code == 1, res.output
    envelope = json.loads(res.stdout)
    cli_findings = envelope["data"]["files"][0]["findings"]
    assert cli_findings
    for finding in cli_findings:
        assert finding["code"] in PROBLEM_CODES, finding
        assert finding["code"] != RULE_FAILED, finding
