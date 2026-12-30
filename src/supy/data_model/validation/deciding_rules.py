"""Let the rules of ``rule_check`` decide in place of the checks they stand beside.

The checks written as Python functions (``catalogue``) decide by default. With
``SUEWS_VALIDATOR=graph`` in the environment, a rule kept as data decides wherever it
stands beside something that a function says (:data:`STANDS_BESIDE`). Everything else
the functions say stays, also where a rule could not be judged or does not apply, so
that no check is lost by the choice. The registry of the functions asks here, so the
choice holds for ``suews validate``, for loading a configuration and for the check
before a run alike. The sum of the land cover fractions is also held to the same limit
outside the registry, where the model is handed over to the run.
"""

from __future__ import annotations

from collections.abc import Collection, Iterable, Iterator, Mapping
import os
import re
from typing import TYPE_CHECKING, NamedTuple

if TYPE_CHECKING:
    from .catalogue.rules_core import ValidationContext, ValidationResult
    from .rule_check import Finding

__all__ = [
    "SETTING",
    "STANDS_BESIDE",
    "Beside",
    "DecidingRules",
    "judge_rules",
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

    def _result(
        self, key: _Subject, finding: Finding, old: list[ValidationResult]
    ) -> ValidationResult:
        """Return *finding* as a result, at the place of the one that it replaces."""
        from .catalogue.rules_core import (  # ruff: ignore[import-outside-top-level]
            RulesRegistry,
            ValidationResult,
        )

        subject, index = key
        sites = self._context.view.sites
        site = next((site for site in sites if site.index == index), None)
        named = f"Site '{site.name}': " if site and len(sites) > 1 else ""
        return ValidationResult(
            status=_STATUS[finding.gives],
            category=RulesRegistry.get_metadata(subject.rule).category,
            parameter=old[0].parameter if len(old) == 1 else finding.paths[0],
            path=old[0].path if len(old) == 1 else None,
            site_index=index,
            site_gridid=site.gridid if site else None,
            message=named + finding.message,
            code=old[0].code if len(old) == 1 else subject.code,
            verdict="needs_input" if finding.gives == "cannot run" else "notice",
        )


def _corrects(result: ValidationResult) -> bool:
    """Return whether *result* brings a correction, offered or about to be made."""
    return bool(result.patches) or result.verdict == "auto_fix"
