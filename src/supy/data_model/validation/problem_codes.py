"""Problem codes carried by validator findings (gh#2870).

A finding says WHERE (``yaml_path``), WHAT problem (``code``) and WHICH rule
found it (``rule_id``). ``code`` is a lowercase ``domain.problem`` name chosen
by the producer that detects the problem. It names the kind of problem, never
the field, the validation stage, the action taken or the rule; the intended
contract is that the same problem carries the same code across routes (tracked
by cross-route tests).

``PROBLEM_CODES`` holds every code. A code that one catalogue rule introduces is
written, with its meaning, in that rule's own declaration (``own_codes``); the
rest stand in the table below: those that several checks share and those of the
steps around the rules. The table cannot be written to from outside. This module
imports nothing from the validator, so any module can use it.
"""

from __future__ import annotations

from collections.abc import Iterable, Mapping
from types import MappingProxyType

#: A field read in every configuration (its schema entry declares no
#: ``read_when`` condition) is absent or null.
FIELD_MISSING = "field.missing"
#: A field read only under a selected option (its ``read_when`` condition
#: holds) is absent or null.
FIELD_NEEDED_BY_SCHEME = "field.needed_by_scheme"

#: Either code for an absent or null field. Which one a field gets is decided
#: by its read condition alone (``read_conditions.absent_field_code``), never
#: by the rule or route that finds it, so the same field gets the same code
#: from every producer.
ABSENT_FIELD_CODES = frozenset({FIELD_MISSING, FIELD_NEEDED_BY_SCHEME})

#: A rule that could not run to completion.
RULE_FAILED = "validator.rule_failed"
#: Shared execution-lifecycle codes emitted by the validator runner rather than
#: a rule's own domain logic.
SHARED_EXECUTION_CODES: frozenset[str] = frozenset({RULE_FAILED})
#: A passing check.
CHECK_PASSED = "validator.check_passed"
#: The validator itself failed, rather than finding a problem in the input.
INTERNAL_ERROR = "validator.internal_error"

#: The configuration file could not be read as a YAML document at all.
PARSE_FAILURE_CODES = frozenset({
    "document.yaml_syntax",
    "document.not_mapping",
    "document.not_found",
})


_CODES: dict[str, str] = {
    "building.same_value_unchecked": (
        "Same-value facade uniformity check was not run because the active "
        "scheme or input state leaves it unchecked."
    ),
    "config.invalid_state": (
        "Configuration fails a cross-field or model-level consistency invariant."
    ),
    "config.unavailable": (
        "Validated configuration model could not be constructed for readiness "
        "or runtime checks."
    ),
    "document.invalid": (
        "Configuration document fails structural document-level constraints "
        "(such as duplicate YAML keys or disallowed graph aliases)."
    ),
    "document.normalisation_failed": (
        "Configuration document could not be normalised to the current schema "
        "representation."
    ),
    "document.not_found": (
        "Configuration file path does not exist or cannot be located."
    ),
    "document.not_mapping": (
        "Top-level YAML configuration document is not a key-value mapping."
    ),
    "document.schema_older": (
        "Configuration declares an older schema version that requires "
        "migration or compatibility handling."
    ),
    "document.schema_unsupported": (
        "Configuration declares a schema version unsupported by this validator."
    ),
    "document.unreadable": (
        "Configuration file could not be read or decoded as UTF-8 text."
    ),
    "document.yaml_syntax": ("Configuration file contains invalid YAML syntax."),
    "field.legacy_name": (
        "Configuration uses a retired or legacy parameter name instead of the "
        "current canonical name."
    ),
    "field.missing": (
        "Required configuration field read in every run is absent or null."
    ),
    "field.needed_by_scheme": (
        "Configuration field required by an active physics or model option is "
        "absent or null."
    ),
    "field.omitted": (
        "Optional or defaulted field was omitted and supplied with its model "
        "default or derived value."
    ),
    "field.spelling_clash": (
        "Configuration specifies two conflicting spellings or aliases for the "
        "same parameter."
    ),
    "field.unknown": (
        "Configuration contains an unrecognised field not permitted by the schema."
    ),
    "field.unused_value": (
        "Field carries a value that is unused under the selected model options "
        "and can be cleared."
    ),
    "forcing.height_below_canopy": (
        "Forcing measurement height lies at or below the urban canopy or "
        "displacement height."
    ),
    "forcing.invalid": (
        "Forcing file reference or forcing data fails structural or content validation."
    ),
    "forcing.run_period": (
        "Forcing preparation, run-period coverage, or physics validation "
        "failed for the configured simulation period."
    ),
    "forcing.runtime_warning": (
        "Forcing check deferred or issued a non-blocking runtime warning."
    ),
    "forcing.sunshine_at_night": (
        "A forcing file has sunshine in an hour that is night at the site: the mean "
        "``kdown`` of the hour is above 10 W m-2, and the centre of the sun stays more "
        "than 0.833 degrees below the horizon for all of it, so between sunset and "
        "sunrise. The hours are those of the clock of the file, or its rows if these "
        "are longer. Given only with SUEWS_VALIDATOR=graph."
    ),
    "forcing.timestep_mismatch": (
        "Forcing data cadence does not match the configured model timestep."
    ),
    "geography.timezone_mismatch": (
        "Site UTC timezone offset is inconsistent with the location's "
        "standard UTC offset for the simulation year."
    ),
    "initial_state.seasonal_value": (
        "Initial state (LAI, albedo, or temperature) does not match the "
        "expected seasonal value for the start date."
    ),
    "land_cover.all_fractions_zero": (
        "All seven land-cover surface fractions are zero or missing."
    ),
    "land_cover.fraction_drift": (
        "Land-cover surface fractions do not sum to 1.0, by so little that a "
        "corrected value for one surface is proposed."
    ),
    "land_cover.fraction_sum": (
        "Land-cover surface fractions do not sum to 1.0."
    ),
    "land_cover.frontal_area": (
        "Frontal area index is inconsistent with building or tree plan geometry."
    ),
    "profile.bad_keys": (
        "Diurnal or sub-hourly profile contains invalid or unrecognised slot keys."
    ),
    "profile.incomplete": (
        "Diurnal or sub-hourly profile is missing required slots, malformed, "
        "or contains invalid or prohibited values."
    ),
    "run.bounds_invalid": (
        "Simulation start or end date bounds are malformed or unordered."
    ),
    "run.season_unknown": (
        "Simulation season could not be determined from the configured start "
        "date and latitude."
    ),
    "runtime.backend_unavailable": (
        "Compiled SUEWS execution backend is unavailable in this environment."
    ),
    "runtime.restart_grid_mismatch": (
        "Checkpoint grid IDs do not match the configured site grid IDs."
    ),
    "runtime.restart_invalid": (
        "Restart checkpoint, site grid IDs, or runtime preflight checks failed."
    ),
    "scheme.experimental": (
        "Configuration enables an experimental physics or model scheme."
    ),
    "scheme.incompatible": (
        "Selected physics or model options are incompatible with each other."
    ),
    "scheme.unknown_name": (
        "Physics option specifies an unrecognised scheme name or code."
    ),
    "site.duplicate_gridiv": (
        "Two or more configured sites share the same effective gridiv identifier."
    ),
    "validator.check_passed": (
        "Validation check completed without reporting a problem."
    ),
    "validator.cleanup_warning": (
        "Validator could not remove a temporary working artefact after a run."
    ),
    "validator.fix_oscillation": (
        "Iterative scientific fix planner detected oscillating patches and stopped."
    ),
    "validator.init_failed": (
        "Validation pipeline could not initialise from the supplied input."
    ),
    "validator.internal_error": (
        "Unexpected internal validator error prevented normal check execution."
    ),
    "validator.patch_conflict": (
        "Two scientific fix proposals targeted the same YAML path with "
        "conflicting values."
    ),
    "validator.rule_failed": (
        "A validation rule raised an unexpected exception and did not finish."
    ),
    "validator.suggestion_not_applied": (
        "The suggestions the user asked to accept were not applied, because "
        "the file has errors to correct first."
    ),
    "validator.suggestion_not_offered": (
        "A suggestion the user asked to accept is not one the validator makes "
        "for this file."
    ),
    "validator.summary": ("Summary record emitted at the end of a validation pass."),
    "value.invalid": ("Parameter value fails a domain validation constraint."),
    "value.not_allowed": ("Parameter value is not among the allowed discrete values."),
    "value.not_finite": (
        "Numeric parameter value is NaN, infinite, or overflows float range."
    ),
    "value.out_of_range": (
        "Numeric or sequence parameter value lies outside its permitted bounds."
    ),
    "value.wrong_order": (
        "Paired parameter values violate a required ordering constraint."
    ),
    "value.wrong_type": (
        "Parameter value has the wrong data type for its schema field."
    ),
    "vertical_layers.dimension_mismatch": (
        "Vertical or thermal layer array length does not match the required "
        "layer count."
    ),
    "vertical_layers.too_many": (
        "Number of vertical layers exceeds the model maximum."
    ),
}

#: Every valid problem code and its meaning. The code of every ``Issue`` and
#: ``ValidationResult`` must be a key of this mapping.
PROBLEM_CODES: Mapping[str, str] = MappingProxyType(_CODES)


#: Which rule introduced each code that is not in the table above.
_OWNERS: dict[str, str] = {}

#: What to do about an unknown code; the end of several error messages.
HOW_TO_ADD_A_CODE = (
    "write a new code, with its meaning, in the own_codes of its rule, or in the "
    "table in supy.data_model.validation.problem_codes if several rules report it"
)


def declare_problem_codes(
    rule_id: str, own_codes: Mapping[str, str], codes: Iterable[str] = ()
) -> None:
    """Add the codes that a rule introduces, with what each one means.

    Parameters
    ----------
    rule_id : str
        The rule. Declaring the same rule again changes nothing.
    own_codes : Mapping[str, str]
        Each new code and its meaning.
    codes : Iterable of str
        Every code that the rule can report.

    Raises
    ------
    ValueError
        If a new code stands in the table already or has another meaning, or if
        another rule introduced one of the codes.
    """
    for code in {**own_codes, **dict.fromkeys(codes)}:
        owner = _OWNERS.get(code)
        if owner is None and code in own_codes and code in _CODES:
            raise ValueError(
                f"Rule {rule_id!r}: problem code {code!r} is in the table in "
                "problem_codes.py already; name it in codes"
            )
        if owner not in {None, rule_id}:
            raise ValueError(
                f"Rule {rule_id!r}: rule {owner!r} introduces problem code {code!r}; "
                "a code of several rules belongs in the table in problem_codes.py"
            )
        if owner and code in own_codes and own_codes[code] != _CODES[code]:
            raise ValueError(
                f"Rule {rule_id!r}: problem code {code!r} already has another meaning"
            )
    _CODES.update(own_codes)
    _OWNERS.update(dict.fromkeys(own_codes, rule_id))


#: Private marks on ``vertical_layer_dimensions`` findings, not problem codes
#: (``Issue._layer_check``): an array whose length does not match ``nlayer``,
#: an ``nlayer`` above its limit (structure pass only), and any other layer
#: input (science pass only). Deduplication of the two passes reads these, so
#: renaming a code cannot change which findings it drops.
LAYER_LENGTH = "length"
LAYER_LIMIT = "limit"
LAYER_INPUT = "input"


def is_known_problem_code(code: object) -> bool:
    """Whether *code* is a registered entry in :data:`PROBLEM_CODES`."""
    return isinstance(code, str) and code in PROBLEM_CODES
