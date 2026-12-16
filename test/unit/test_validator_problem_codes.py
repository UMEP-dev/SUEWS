"""A finding's ``code`` names its problem, separately from its ``rule_id`` (gh#2870).

Each test edits the shipped sample configuration in memory and checks the
codes the validator's public entry points report: one rule that finds two
kinds of problem gives two codes, and one problem found through two routes
(a catalogue rule and a model validator) gives one code.
"""

from __future__ import annotations

import copy
from importlib import resources

from pydantic import ValidationError
import pytest
import yaml

from supy.data_model.core import SUEWSConfig
from supy.data_model.core.field_errors import StructuredRuleError
from supy.data_model.validation import validate_config
from supy.data_model.validation.problem_codes import PROBLEM_CODE_RE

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
    catalogue = [
        issue
        for issue in report.issues
        if issue.phase == "B" and issue.yaml_path == _OHM_THRESHOLD
    ]
    model_check = [
        issue
        for issue in report.issues
        if issue.phase == "C" and issue.yaml_path == _OHM_THRESHOLD
    ]

    assert model_codes == {"field.needed_by_scheme"}
    assert catalogue, report.issues
    assert model_check, report.issues
    assert {issue.code for issue in catalogue} == {"field.needed_by_scheme"}
    assert {issue.code for issue in model_check} == {"field.needed_by_scheme"}
    # Different rules found it; the route and the rule do not change the code.
    assert {issue.rule_id for issue in catalogue} != {
        issue.rule_id for issue in model_check
    }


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


def _codes_at(report, path: str, phase: str) -> set[str]:
    """Problem codes one pass reported at *path*, without skipped-check notes."""
    return {
        issue.code
        for issue in report.issues
        if issue.phase == phase
        and issue.yaml_path == path
        and issue.code != "validator.rule_skipped"
    }


def test_null_always_read_field_is_field_missing_on_every_route() -> None:
    """A null latitude is ``field.missing`` from the catalogue and model check alike."""
    doc = _sample()
    doc["sites"][0]["properties"]["lat"] = None
    path = "sites[0].properties.lat"

    report = validate_config(doc, forcing="off")

    assert _codes_at(report, path, "A") == {"field.missing"}
    assert _codes_at(report, path, "B") == {"field.missing"}
    assert _codes_at(report, path, "C") == {"field.missing"}


def test_null_physics_switch_is_field_missing_on_every_route() -> None:
    """A physics switch is always read, so a null one is ``field.missing``."""
    doc = _sample()
    doc["model"]["physics"]["stability"] = None
    path = "model.physics.stability"

    report = validate_config(doc, forcing="off")

    assert _codes_at(report, path, "A") == {"field.missing"}
    physics_params = {
        issue.code
        for issue in report.issues
        if issue.rule_id == "physics_params" and issue.yaml_path == path
    }
    assert physics_params == {"field.missing"}
    assert _codes_at(report, path, "C") == {"field.missing"}


def test_null_scheme_dependent_field_is_needed_by_scheme_on_every_route() -> None:
    """A field read only under the selected roughness option keeps one code."""
    from supy.data_model.validation.pipeline.consistency_checks import (  # ruff: ignore[import-outside-top-level]
        pydantic_problem_code,
    )

    doc = _sample()
    doc["sites"][0]["properties"]["z0m_in"] = {"value": None}
    path = "sites[0].properties.z0m_in"

    report = validate_config(doc, forcing="off")

    assert _codes_at(report, path, "A") == {"field.needed_by_scheme"}
    assert _codes_at(report, path, "B") == {"field.needed_by_scheme"}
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
        assert _codes_at(report, path, "C") == {expected}, raw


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
    doc["model"]["physics"]["storage_heat"] = {"value": 5}
    dz = _land_cover(doc)["paved"]["thermal_layers"]["dz"]
    dz["value"] = dz["value"][:-1]
    path = "sites[0].properties.land_cover.paved.thermal_layers.dz"

    report = validate_config(doc, forcing="off", science_fixes="off")

    assert _codes_at(report, path, "B") == {"vertical_layers.dimension_mismatch"}


# --- Vertical-layer deduplication reads a private mark, not the code ---------


def _vertical_layer_findings(edit) -> list[tuple[str, str, str]]:
    doc = _sample()
    doc["model"]["physics"]["storage_heat"] = {"value": 5}
    doc["model"]["physics"]["ohm_inc_qf"] = {"value": 0}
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
        if issue.code != "validator.rule_skipped"
        and (
            issue.rule_id in rule_ids
            or issue.yaml_path == path
            or str(issue.yaml_path).startswith(f"{path}.")
        )
    }


def _snow_on(doc: dict) -> dict:
    doc["model"]["physics"]["snow"] = {"value": 1}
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
        routes = {issue.phase for issue in report.issues if issue.yaml_path == path}

        assert _codes_for(report, path) == {expected}, path
        assert {"B", "C"} <= routes, (path, routes)


def test_boolean_land_cover_fraction_is_wrong_type_on_every_route() -> None:
    """The model validator's refusal of a boolean ``sfr`` names its type."""
    path = "sites[0].properties.land_cover.paved.sfr"
    doc = _sample()
    _land_cover(doc)["paved"]["sfr"]["value"] = True

    report = validate_config(doc, forcing="off", mode="dev")

    assert _codes_at(report, path, "B") == {"value.wrong_type"}
    assert _codes_at(report, path, "C") == {"value.wrong_type"}


def test_malformed_sites_are_wrong_type_on_every_route() -> None:
    """``sites`` that is not a list, or holds a non-mapping, is ``value.wrong_type``."""
    for sites, path in (("x", "sites"), ([3], "sites[0]")):
        doc = _sample()
        doc["sites"] = sites

        report = validate_config(doc, forcing="off", mode="dev")
        rules = {issue.rule_id for issue in report.issues if issue.yaml_path == path}

        assert _codes_for(report, path) == {"value.wrong_type"}, sites
        assert {"site_structure", "pydantic_model"} <= rules, rules


def test_refused_physics_switch_has_one_code_per_value() -> None:
    """Each branch of a switch's type that refuses one value names it alike.

    A number that selects no scheme is ``scheme.unknown_name``; a list or a
    fractional number cannot name a scheme and is ``value.wrong_type``. The
    model check still reports each refusing branch, as before gh#2870.
    """
    physics = "model.physics"
    cases = (
        ("net_radiation", 999, "scheme.unknown_name"),
        ("net_radiation", {"value": 999}, "scheme.unknown_name"),
        ("net_radiation", [1], "value.wrong_type"),
        ("net_radiation", {"value": [1]}, "value.wrong_type"),
        ("stability", 1.5, "value.wrong_type"),
        ("stability", {"value": 1.5}, "value.wrong_type"),
    )
    for key, value, expected in cases:
        doc = _sample()
        doc["model"]["physics"][key] = value
        path = f"{physics}.{key}"

        report = validate_config(doc, forcing="off", mode="dev")
        model_check = [
            issue
            for issue in report.issues
            if issue.phase == "C"
            and issue.yaml_path in {path, f"{path}.value"}
        ]

        assert _codes_for(report, path) == {expected}, (key, value)
        assert len(model_check) == 2, (key, value, model_check)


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
    rules = {issue.rule_id for issue in report.issues if issue.yaml_path == path}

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
        doc["model"]["physics"]["net_radiation"] = {"value": 1003}
        doc["sites"][0]["properties"]["vertical_layers"]["nlayer"] = {"value": value}

        report = validate_config(doc, forcing="off", mode="dev")
        structure = {
            issue.code
            for issue in report.issues
            if issue.rule_id == "vertical_layer_dimensions"
            and issue.yaml_path == path
            and issue.code != "validator.rule_skipped"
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
    rules = {issue.rule_id for issue in report.issues if issue.yaml_path == "sites"}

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
    doc["model"]["physics"]["net_radiation"] = {"value": 1003}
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
    canopy_doc["model"]["physics"]["net_radiation"] = {"value": 1003}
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
