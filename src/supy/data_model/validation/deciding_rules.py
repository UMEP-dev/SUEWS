"""Let the rules of ``rule_check`` decide in place of the checks they stand beside.

The checks written as Python functions (``catalogue``) decide by default. With
``SUEWS_VALIDATOR=graph`` in the environment, a rule kept as data decides wherever it
stands beside something that a function says (:data:`STANDS_BESIDE`). Everything else
the functions say stays, also where a rule could not be judged, so that no check is
lost by the choice. The registry of the functions asks here, so the choice holds for
``suews validate``, for loading a configuration and for the check before a run alike.
"""

from __future__ import annotations

from collections.abc import Iterable, Iterator, Mapping
from functools import cached_property
import os
import re
from typing import TYPE_CHECKING, NamedTuple

if TYPE_CHECKING:
    from .catalogue.rules_core import ValidationContext, ValidationResult
    from .rule_check import Finding, Report

__all__ = ["SETTING", "STANDS_BESIDE", "Beside", "DecidingRules", "rules_decide"]

#: The environment variable that says which checks decide.
SETTING = "SUEWS_VALIDATOR"
_FUNCTIONS, _GRAPH = "functions", "graph"


class Beside(NamedTuple):
    """What a rule stands beside: one of the things that a function says.

    ``rule`` is the id of the function in the catalogue, ``words`` a regular expression
    for its message there, as one function can say several things, and ``code`` the
    problem code that it gives.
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


def says(message: str, words: str) -> bool:
    """Return whether the *message* of a function has the *words* of a rule beside it."""
    # The name of a site is the user's own text.
    return bool(re.search(words, re.sub(r"^Site '.*?': ", "", message)))


def site_of(*paths: str) -> int | None:
    """Return the index of the site that *paths* lie in, None if all are outside."""
    inside = re.search(r"^sites\[(\d+)\]", "\n".join(paths), re.MULTILINE)
    return int(inside[1]) if inside else None


class DecidingRules:
    """The rules kept as data, judged once on the configuration of *context*."""

    def __init__(self, context: ValidationContext):
        self._context = context

    @cached_property
    def _report(self) -> Report:
        from .rule_check import check_config  # ruff: ignore[import-outside-top-level]

        # A model stands for itself: its document holds what some functions read only.
        model = self._context.model
        return check_config(self._context.yaml_data if model is None else model)

    def _findings(self, rule_id: str) -> list[Finding]:
        names = {
            name for name, beside in STANDS_BESIDE.items() if beside.rule == rule_id
        }
        return [f for f in self._report.findings if f.rule in names] if names else []

    def find(self, rule_id: str) -> bool:
        """Return whether a rule beside the function *rule_id* is not met somewhere."""
        return bool(self._findings(rule_id))

    def decide(
        self, rule_id: str, results: Iterable[ValidationResult]
    ) -> Iterator[ValidationResult]:
        """Yield what counts where the function *rule_id* gives *results*.

        These are the findings of the rules beside the function, and those *results*
        that no rule stands beside. A result also stays where a rule beside it was held
        back at that site and no other rule about the same words found anything there.
        """
        from .catalogue.rules_core import (  # ruff: ignore[import-outside-top-level]
            ValidationResult,
        )

        beside = {n: b for n, b in STANDS_BESIDE.items() if b.rule == rule_id}
        if not beside:
            yield from results
            return
        sites = {site.index: site for site in self._context.view.sites}
        told: set[tuple[Beside, int | None]] = set()
        for finding in self._findings(rule_id):
            place, site = beside[finding.rule], site_of(*finding.paths)
            told.add((place, site))
            stops = finding.gives == "cannot run"
            named = (
                f"Site '{sites[site].name}': "
                if site in sites and len(sites) > 1
                else ""
            )
            yield ValidationResult(
                status="ERROR" if stops else "WARNING",
                category=self._category(rule_id),
                parameter=finding.paths[0],
                site_index=site,
                site_gridid=sites[site].gridid if site in sites else None,
                message=named + finding.message,
                code=place.code,
                verdict="needs_input" if stops else "notice",
            )
        open_ = {
            (beside[held.rule], site_of(path))
            for held in self._report.not_checked
            if held.rule in beside
            for path in held.needs
        }
        for result in results:
            places = {b for b in beside.values() if says(result.message, b.words)}
            decided = places and result.status in {"ERROR", "WARNING"}
            if decided and not any(
                self._left(place, result, told, open_) for place in places
            ):
                continue
            yield result

    @staticmethod
    def _left(
        place: Beside,
        result: ValidationResult,
        told: set[tuple[Beside, int | None]],
        open_: set[tuple[Beside, int | None]],
    ) -> bool:
        """Return whether *result* is left to the function, as no rule could decide."""
        site = result.site_index
        waiting = {s for b, s in open_ if b == place}
        if site is None:
            return bool(waiting - {s for b, s in told if b == place})
        return (place, site) not in told and bool({site, None} & waiting)

    @staticmethod
    def _category(rule_id: str) -> str:
        from .catalogue import RulesRegistry  # ruff: ignore[import-outside-top-level]

        return RulesRegistry.get_metadata(rule_id).category
