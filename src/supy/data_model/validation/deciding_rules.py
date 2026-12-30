"""Let the rules of ``rule_check`` decide in place of the checks they stand beside.

The checks written as Python functions (``catalogue``) decide by default. With
``SUEWS_VALIDATOR=graph`` in the environment, a rule kept as data decides wherever it
stands beside something that a function says (:data:`STANDS_BESIDE`). Everything else
the functions say stays, also where a rule could not be judged or does not apply, so
that no check is lost by the choice. The registry of the functions asks here, so the
choice holds for ``suews validate``, for loading a configuration and for the check
before a run alike. The sum of the land cover fractions is also held to the same limit
outside the registry, where the model is handed over to the run.

A value that is missing or cannot be used in the run counts too, unless a function
already stops the configuration for it. ``suews validate`` and the check before a run
ask for that. Loading does not, as it takes a configuration that is still being filled
in.
"""

from __future__ import annotations

from collections.abc import Collection, Iterable, Iterator, Mapping
import os
import re
from typing import TYPE_CHECKING, NamedTuple

from ..core.field_errors import RuleFinding
from .problem_codes import ABSENT_FIELD_CODES
from .read_conditions import absent_field_code

if TYPE_CHECKING:
    from ..core.config import SUEWSConfig
    from .catalogue.rules_core import ValidationContext, ValidationResult
    from .rule_check import Finding

__all__ = [
    "ON_VALUES",
    "SETTING",
    "STANDS_BESIDE",
    "Beside",
    "DecidingRules",
    "Told",
    "is_told",
    "judge_rules",
    "refused_values",
    "rules_decide",
]

#: The environment variable that says which checks decide.
SETTING = "SUEWS_VALIDATOR"
_FUNCTIONS, _GRAPH = "functions", "graph"


class Beside(NamedTuple):
    """What a rule stands beside: one of the things that a function says.

    ``rule`` is the id of the function in the catalogue, ``words`` a regular expression
    for its message there, as one function can say several things, and ``code`` the
    problem code of a finding where the function itself says nothing.
    """

    rule: str
    words: str
    code: str


_IN_CANOPY = Beside(
    # The function says one of these two things at most: they share their words.
    "forcing_height",
    r"must (be greater than|exceed)",
    "forcing.height_below_canopy",
)

STANDS_BESIDE: Mapping[str, Beside] = {
    "roughness_length_below_displacement": Beside(
        "roughness_length_order", "", "value.wrong_order"
    ),
    "computed_roughness_not_zero": Beside(
        "macdonald_roughness_length", "", "scheme.incompatible"
    ),
    "forcing_height_above_given_roughness": Beside(
        "forcing_height_above_roughness", "", "value.wrong_order"
    ),
    "forcing_height_above_computed_roughness": Beside(
        "forcing_height_above_computed_roughness", "", "forcing.height_below_canopy"
    ),
    "forcing_height_above_canopy": _IN_CANOPY,
    "forcing_height_above_mean_building": _IN_CANOPY,
    "forcing_height_low_for_mean_building": Beside(
        "forcing_height", r"minimum \(\S+ mean", "forcing.height_unusual"
    ),
    "forcing_height_low_for_tallest_building": Beside(
        "forcing_height", r"minimum \(\S+ max", "forcing.height_unusual"
    ),
    "forcing_height_high_for_mean_building": Beside(
        "forcing_height", r"maximum \(\S+ mean", "forcing.height_unusual"
    ),
    "land_cover_sum": Beside(
        "land_cover",
        r"^(Surface fractions sum to|All surface fractions are zero)",
        "land_cover.fraction_sum",
    ),
    "hf08_needs_canopy": Beside("forced_rsl_canopy", "", "scheme.incompatible"),
    "vg00_suits_buildings": Beside(
        "heat_roughness_without_buildings", "", "scheme.unsuited_site"
    ),
    "spartacus_needs_facet_storage_heat": Beside(
        "option_dependencies", "not supported with SPARTACUS", "scheme.incompatible"
    ),
    "layer_heights_rise": Beside(
        "spartacus_geometry",
        r"height\[\d+\] \(\S+\) must be above",
        "value.wrong_order",
    ),
    "layer_not_overfull": Beside(
        "spartacus_geometry",
        r"veg_frac\[\d+\] \(\S+\) exceeds 1",
        "spartacus.fraction_sum",
    ),
}


#: The rule id of a finding on a single value.
ON_VALUES = "value_in_use"
_STATUS = {"cannot run": "ERROR", "doubt": "WARNING"}

#: What is judged, and the index of the site.
_Subject = tuple[Beside, "int | None"]


def rules_decide() -> bool:
    """Return whether the environment lets the rules kept as data decide.

    Raises
    ------
    ValueError
        If ``SUEWS_VALIDATOR`` is set to something that is no choice.
    """
    chosen = os.environ.get(SETTING, "").strip().lower() or _FUNCTIONS
    if chosen not in {_FUNCTIONS, _GRAPH}:
        raise ValueError(
            f"{SETTING} is {os.environ[SETTING]!r}. It has to be {_GRAPH!r}, "
            f"{_FUNCTIONS!r} or not set, which is the same as {_FUNCTIONS!r}."
        )
    return chosen == _GRAPH


def judge_rules(
    context: ValidationContext, functions: Collection[str]
) -> DecidingRules | None:
    """Judge the rules on *context*, if one of them stands beside *functions*."""
    beside = {subject.rule for subject in STANDS_BESIDE.values()}
    return None if beside.isdisjoint(functions) else DecidingRules(context)


def says(message: str, words: str) -> bool:
    """Return whether the *message* of a function has the *words* of a rule beside it."""
    # The name of a site is the user's own text.
    return bool(re.search(words, re.sub(r"^Site '.*?': ", "", message)))


def site_of(*paths: str) -> int | None:
    """Return the index of the site that *paths* lie in, None if all are outside."""
    inside = re.search(r"^sites\[(\d+)\]", "\n".join(paths), re.MULTILINE)
    return int(inside[1]) if inside else None


class Told(NamedTuple):
    """What a function says: the place, the message and the problem code."""

    place: str | None
    message: str
    code: str


def is_told(place: str, code: str, told: Iterable[Told]) -> bool:
    """Return whether one of *told* is about the value at *place*.

    What is missing in a block around the value may name the value by the block that it
    is in, as ``summer_dry`` does for ``ohm_coef.summer_dry.a2``.
    """
    from .check_differences import is_on  # ruff: ignore[import-outside-top-level]

    def names_its_block(other: Told) -> bool:
        block, inside = f"{other.place}.", place
        if not {code, other.code} <= ABSENT_FIELD_CODES or not inside.startswith(block):
            return False
        parts = inside.removeprefix(block).split(".")
        return any(re.search(rf"\b{re.escape(p)}\b", other.message) for p in parts)

    return any(
        is_on(other.place, other.message, [place]) or names_its_block(other)
        for other in told
    )


def _code_of(finding: Finding) -> str:
    """Return the problem code of a *finding* on a single value."""
    return absent_field_code(finding.paths[0]) if finding.missing else "value.invalid"


def refused_values(
    config: SUEWSConfig, others: Iterable[RuleFinding]
) -> list[RuleFinding]:
    """Return the values of *config* that are missing or cannot be used in the run.

    A value that one of *others* is about is left to it. Without the setting there are
    none: then only the functions speak.
    """
    if not rules_decide():
        return []
    from .rule_check import check_config  # ruff: ignore[import-outside-top-level]

    told = [Told(other.path, other.message, other.code) for other in others]
    return [
        RuleFinding(
            rule_id=ON_VALUES,
            message=finding.message,
            code=_code_of(finding),
            path=finding.paths[0],
            site_index=site_of(finding.paths[0]),
        )
        for finding in check_config(config).findings
        if finding.rule is None
        and not is_told(finding.paths[0], _code_of(finding), told)
    ]


class DecidingRules:
    """What the rules kept as data say on the configuration of *context*."""

    def __init__(self, context: ValidationContext):
        from .rule_check import check_config  # ruff: ignore[import-outside-top-level]

        self._context = context
        # A model stands for itself: its document holds what some functions read only.
        judged = context.yaml_data if context.model is None else context.model
        self._report = check_config(judged)

    def speaks_beside(self, rule_id: str) -> bool:
        """Return whether a rule beside the function *rule_id* is not met somewhere."""
        return any(
            finding.rule and STANDS_BESIDE[finding.rule].rule == rule_id
            for finding in self._report.findings
        )

    def decide(
        self, rule_id: str, results: Iterable[ValidationResult]
    ) -> Iterator[ValidationResult]:
        """Yield what counts where the function *rule_id* gives *results*.

        These are the findings of the rules beside the function, and those *results*
        that no rule stands beside. A result on the same subject and site also stays

        - where no rule on the subject was judged, as none applies there,
        - where a rule was held back and no other rule on the subject found anything,
        - where it brings a correction, which a rule cannot do.
        """
        beside = {n: b for n, b in STANDS_BESIDE.items() if b.rule == rule_id}
        subjects = dict.fromkeys(beside.values())
        others: list[ValidationResult] = []
        said: dict[_Subject, list[ValidationResult]] = {}
        failure: Exception | None = None
        try:
            for result in results:
                words = [b for b in subjects if says(result.message, b.words)]
                if words and (_corrects(result) or result.status in _STATUS.values()):
                    said.setdefault((words[0], result.site_index), []).append(result)
                else:
                    others.append(result)
        except Exception as exc:  # What was said before it failed counts too.
            failure = exc

        kept = {key for key, old in said.items() if any(map(_corrects, old))}
        found: dict[_Subject, list[Finding]] = {}
        for finding in self._report.findings:
            if finding.rule in beside:
                key = (beside[finding.rule], site_of(*finding.paths))
                found.setdefault(key, []).append(finding)
        for key, findings in found.items():
            if key not in kept:
                # What is said once for all sites has the place in the file too.
                old = said.get(key) or said.get((key[0], None), [])
                yield from (self._result(key, finding, old) for finding in findings)

        for key, old in said.items():
            if key in kept or self._leaves_open(key, found):
                yield from old
        yield from others
        if failure is not None:
            raise failure

    def _leaves_open(self, key: _Subject, found: Collection[_Subject]) -> bool:
        """Return whether the rules on a subject do not settle it at its site.

        None stands for all sites, in what a function says and in what holds a rule
        back.
        """
        subject, site = key
        report = self._report
        judged = {
            done.site for done in report.judged if STANDS_BESIDE[done.rule] == subject
        }
        held = {
            site_of(path)
            for rule in report.not_checked
            if STANDS_BESIDE[rule.rule] == subject
            for path in rule.needs
        }
        failed = {at for about, at in found if about == subject}
        if site is None:
            every = {each.index for each in self._context.view.sites}
            return bool(held - failed) or not (failed or every <= judged)
        return not failed & {site, None} and bool(
            held & {site, None} or site not in judged
        )

    def on_values(
        self, results: Iterable[ValidationResult]
    ) -> Iterator[ValidationResult]:
        """Yield what counts on single values, after all functions gave *results*.

        A value that one of them already stops the configuration for is left to it.
        """
        told = [
            Told(result.path or result.parameter, result.message, result.code)
            for result in results
            if result.status == "ERROR"
        ]
        for finding in self._report.findings:
            place, code = finding.paths[0], _code_of(finding)
            if finding.rule is None and not is_told(place, code, told):
                index = site_of(place)
                yield self._made(finding, index, place, "MODEL_OPTIONS", code)

    def _result(
        self, key: _Subject, finding: Finding, old: list[ValidationResult]
    ) -> ValidationResult:
        """Return *finding* as a result, at the place of the one that it replaces."""
        from .catalogue.rules_core import (  # ruff: ignore[import-outside-top-level]
            RulesRegistry,
        )

        subject, index = key
        category = RulesRegistry.get_metadata(subject.rule).category
        made = self._made(finding, index, finding.paths[0], category, subject.code)
        if len(old) == 1:
            made.parameter, made.path = old[0].parameter, old[0].path
            made.code = old[0].code
        return made

    def _made(
        self, finding: Finding, index: int | None, place: str, category: str, code: str
    ) -> ValidationResult:
        """Return *finding* on the site of number *index* as a result at *place*."""
        from .catalogue.rules_core import (  # ruff: ignore[import-outside-top-level]
            ValidationResult,
        )

        sites = self._context.view.sites
        site = next((site for site in sites if site.index == index), None)
        named = f"Site '{site.name}': " if site and len(sites) > 1 else ""
        return ValidationResult(
            status=_STATUS[finding.gives],
            category=category,
            parameter=place,
            site_index=index,
            site_gridid=site.gridid if site else None,
            message=named + finding.message,
            code=code,
            rule_id=None if finding.rule else ON_VALUES,
            verdict="needs_input" if finding.gives == "cannot run" else "notice",
        )


def _corrects(result: ValidationResult) -> bool:
    """Return whether *result* brings a correction, offered or about to be made."""
    return bool(result.patches) or result.verdict == "auto_fix"
