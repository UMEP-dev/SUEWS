"""Compare what the fields say about when a run needs them with the engine itself.

Every field of the data model states when a run reads it (``read_when``) and when
it must be given (``required_when``). The validator reads both. Tests compare them
with the rules, but only a run can tell whether they are true. This script takes
the random configurations of ``random_configuration_check.py`` and tries, for each:

1. to change every value that the run is said not to read: the output must stay
   the same, apart from rounding and from what the model writes for a surface
   without area in the columns of that surface;
2. to leave out every value that is said not to be needed and has no default: the
   run must not stop.

All values are changed at once, so a configuration takes three runs. Only when
something happens is the group halved until the fields that cause it are found. If
an edit ends the whole process, the report names the seed but no field.

A wrong "not read" is only found if the value acts within the two days of the run.
The reverse is not checked: a value that moves nothing here may still be read in
other weather or another season.

Run it from a checkout with SuPy installed::

    python scripts/suews/read_conditions_check.py              # today's seeds
    python scripts/suews/read_conditions_check.py --seed 20261225007 --count 1
"""

from __future__ import annotations

from collections.abc import Callable, Collection, Iterable, Iterator
import copy
from dataclasses import dataclass
from enum import Enum
import operator
import random
import re
import sys
from typing import Any

import numpy as np
import pandas as pd
from pydantic import BaseModel
import random_configuration_check as sweep

RUN_DAYS = 2  # one change of the day, and half the time of the other check
MOST_RUNS = 50  # when looking for the fields that cause one thing
OPEN = "in doubt: its condition cannot be judged"
CHANGED = "read although the field says that it is not"
LEFT_OUT = "needed although the field says that it is not"

# Only the validator looks at these: they ask it to compare the values of a facet.
FOR_THE_VALIDATOR = re.compile(r"model\.physics\.stebbs\.same_\w+$")
# The shares of a surface may not add up to more than one, so they only shrink.
SHARE = re.compile(r"\.waterdist\.to_\w+$")
# Roofs and walls that no scheme of the run uses keep the state they start with,
# and the output shows it.
FACET_STATE = re.compile(r"(Ts|St|SS)_(Roof|Wall)_\d+$")
# The columns of one surface, such as SMDBldgs, Ts_Grass_dyohm or Qn_PavedSnow.
# MeltWater and AddWater belong to the whole site.
OF_ONE_SURFACE = re.compile(
    rf"(?:WU|SMD|St|Alb|SnowR|RO|\w+_)({'|'.join(sweep.OUTPUT_NAMES)})(?:Snow|_\w+)?"
)
# An average weighted by area can differ in the last digits when a value with no
# weight changes. This is the share of a column's largest value that counts as such.
ROUNDING = 1e-12


@dataclass(frozen=True)
class Leaf:
    """One value of a configuration, and the block that holds it."""

    path: str
    owner: BaseModel
    name: str

    @property
    def field(self) -> Any:
        """The declaration of the field."""
        return type(self.owner).model_fields[self.name]

    @property
    def value(self) -> Any:
        """The value, without the wrapper that may hold a reference."""
        return _bare(getattr(self.owner, self.name))

    def set(self, value: Any) -> None:
        """Replace the value without any check of the model."""
        held = getattr(self.owner, self.name)
        if value is not None and _is_wrapper(held):
            held = held.model_copy()
            object.__setattr__(held, "value", value)
            value = held
        object.__setattr__(self.owner, self.name, value)


def _is_wrapper(node: Any) -> bool:
    from supy.data_model.core.type import RefValue

    return isinstance(node, RefValue)


def _bare(node: Any) -> Any:
    return node.value if _is_wrapper(node) else node


def leaves(node: BaseModel, path: str = "") -> Iterator[Leaf]:
    """Yield every value below a block, references aside."""
    for name in type(node).model_fields:
        if name == "ref":
            continue
        here = f"{path}.{name}" if path else name
        held = getattr(node, name)
        if isinstance(held, BaseModel) and not _is_wrapper(held):
            yield from leaves(held, here)
        elif isinstance(held, list) and held and isinstance(held[0], BaseModel):
            for index, member in enumerate(held):
                yield from leaves(member, f"{here}[{index}]")
        else:
            yield Leaf(here, node, name)


LIMITS = {"ge": operator.ge, "gt": operator.gt, "le": operator.le, "lt": operator.lt}


def allows(field: Any, number: float) -> bool:
    """Return whether the limits that the field declares admit a number."""
    return all(
        within(number, limit)
        for rule in field.metadata
        for name, within in LIMITS.items()
        if (limit := getattr(rule, name, None)) is not None
    )


def another_value(value: Any, leaf: Leaf, rng: random.Random) -> Any:
    """Return a different value that the field allows, or the same if there is none."""
    from supy.data_model.core.profile import (
        DAY_NIGHT_PROFILE_MAX,
        DAY_NIGHT_PROFILE_MIN,
        DayNightHourlyProfile,
    )

    if isinstance(value, bool):
        return not value
    if isinstance(value, Enum):
        return rng.choice(
            [item for item in type(value) if item is not value] or [value]
        )
    if isinstance(value, list):
        return [another_value(item, leaf, rng) for item in value]
    if isinstance(value, dict):  # an hourly profile
        return {key: another_value(item, leaf, rng) for key, item in value.items()}
    if not isinstance(value, (int, float)):
        return value
    if SHARE.search(leaf.path):
        return value * 0.9
    steps = (
        [value + 1, value - 1]
        if isinstance(value, int)
        else [value * 0.93, value * 1.07, value + 0.1, value - 0.1]
    )
    # The bounds apply to each hour, so the day's field metadata omits them.
    if isinstance(leaf.owner, DayNightHourlyProfile):
        steps = [
            step
            for step in steps
            if DAY_NIGHT_PROFILE_MIN <= step <= DAY_NIGHT_PROFILE_MAX
        ]
    return rng.choice(
        [step for step in steps if step != value and allows(leaf.field, step)]
        or [value]
    )


def _left_out_by_default(leaf: Leaf) -> bool:
    """Return whether the field may be omitted and has no value then."""
    return (
        not leaf.field.is_required()
        and _bare(leaf.field.get_default(call_default_factory=True)) is None
    )


def _pattern(path: str) -> str:
    return re.sub(r"\[\d+\]", "[*]", path)


def unread_fields(config: BaseModel, graph: Any) -> list[str]:
    """Name the fields whose value the run is said not to read."""
    return sorted({
        _pattern(leaf.path)
        for leaf in leaves(config)
        if graph.is_read(config, leaf.path) is False
        and not FOR_THE_VALIDATOR.match(leaf.path)
    })


def unneeded_fields(config: BaseModel, graph: Any) -> list[str]:
    """Name the given fields that are said not to be needed and have no default."""
    return sorted({
        _pattern(leaf.path)
        for leaf in leaves(config)
        if leaf.value is not None
        and _left_out_by_default(leaf)
        and graph.is_required(config, leaf.path) is False
    })


def _edited(
    config: BaseModel,
    fields: Iterable[str],
    says: Callable[[BaseModel, str], bool | None],
    edit: Callable[[Leaf], Any],
) -> BaseModel:
    """Return a copy with the values of *fields* replaced where *says* answers no.

    A field may stand for the members of a list, of which only some are meant.
    """
    fields = set(fields)
    edited = copy.deepcopy(config)
    for leaf in list(leaves(edited)):
        if _pattern(leaf.path) in fields and says(config, leaf.path) is False:
            leaf.set(edit(leaf))
    return edited


def absent_surfaces(config: BaseModel) -> set[str]:
    """Name the surfaces that have no area at any site, as the output does."""
    return {
        name
        for surface, name in zip(sweep.SURFACES, sweep.OUTPUT_NAMES, strict=True)
        if all(
            _bare(getattr(site.properties.land_cover, surface).sfr) == 0
            for site in config.sites
        )
    }


def moved_columns(
    before: pd.DataFrame, after: pd.DataFrame, absent: Collection[str] = ()
) -> list[str]:
    """Name the output columns that differ by more than rounding.

    The columns of the *absent* surfaces and of unused facets are left aside.
    """
    old, new = before.to_numpy(float), after.to_numpy(float)
    largest = np.where(np.isfinite(old), np.abs(old), 0.0).max(axis=0, initial=0.0)
    with np.errstate(invalid="ignore"):  # infinity less infinity
        close = np.abs(new - old) <= ROUNDING * largest
    differs = ~((old == new) | close | (np.isnan(old) & np.isnan(new)))
    return [
        ".".join(column)
        for column, moved in zip(before.columns, differs.any(axis=0), strict=True)
        if moved
        and not (
            (own := OF_ONE_SURFACE.fullmatch(column[1])) and own.group(1) in absent
        )
        and not (
            column[0] == "EHC"
            and FACET_STATE.match(column[1])
            and all(
                series.notna().all() and series.nunique() == 1
                for series in (before[column], after[column])
            )
        )
    ]


def causes(fields: list[str], effect: Callable[[list[str]], str]) -> dict[str, str]:
    """Find the fields that have an effect, by halving the group.

    ``effect`` describes what a group of fields does, or returns an empty text.
    Fields that act only together are named together, and so are those that are
    left when the runs are used up.
    """
    found: dict[str, str] = {}
    runs = 0

    def look(group: list[str], what: str) -> None:
        nonlocal runs
        if len(group) > 1 and runs < MOST_RUNS:
            middle = len(group) // 2
            halves = [group[:middle], group[middle:]]
            effects = [effect(half) for half in halves]
            runs += 2
            if any(effects):
                for half, seen in zip(halves, effects, strict=True):
                    if seen:
                        look(half, seen)
                return
        found[" + ".join(group)] = what

    if fields and (what := effect(fields)):
        look(fields, what)
    return found


def shortened(drawn: sweep.Configuration) -> sweep.Configuration:
    """Return the configuration with its first days only."""
    config = copy.deepcopy(drawn.config)
    control = config["model"]["control"]
    last = pd.Timestamp(control["start_time"]) + pd.Timedelta(days=RUN_DAYS - 1)
    control["end_time"] = str(last.date())
    forcing = drawn.forcing.iloc[: RUN_DAYS * sweep.STEPS_PER_DAY]
    return sweep.Configuration(drawn.seed, config, forcing, drawn.options)


def run(config: BaseModel, forcing: pd.DataFrame) -> pd.DataFrame:
    """Run a configuration and return all of its output."""
    from supy import SUEWSSimulation

    simulation = SUEWSSimulation()
    simulation.update_config(copy.deepcopy(config), auto_load_forcing=False)
    simulation.update_forcing(forcing)
    return simulation.run(n_jobs=1).df


def load(drawn: sweep.Configuration) -> BaseModel:
    """Return the drawn configuration as the model holds it."""
    from supy.data_model import SUEWSConfig

    return SUEWSConfig.model_validate(copy.deepcopy(drawn.config))


def check_configuration(
    config: BaseModel, forcing: pd.DataFrame, before: pd.DataFrame, graph: Any = None
) -> dict[str, str]:
    """Return what the engine does otherwise than the fields say, by field.

    ``before`` is the output of the configuration as it is.
    """
    from supy.data_model.validation.read_conditions import compile_activation_graph

    graph = graph or compile_activation_graph()
    absent = absent_surfaces(config)

    def attempt(edited: BaseModel) -> tuple[pd.DataFrame | None, str]:
        try:
            return run(edited, forcing), ""
        except KeyboardInterrupt:
            raise
        except BaseException as error:  # a Rust panic is no Exception
            return None, f"the run stops: {sweep.describe_error(error)}"

    def effect_of_change(fields: list[str]) -> str:
        def edit(leaf: Leaf) -> Any:
            rng = random.Random(leaf.path)
            return another_value(leaf.value, leaf, rng)

        after, stopped = attempt(_edited(config, fields, graph.is_read, edit))
        if stopped:
            return stopped
        moved = moved_columns(before, after, absent)
        return f"moves {len(moved)} columns: {', '.join(moved[:5])}" if moved else ""

    def effect_of_leaving_out(fields: list[str]) -> str:
        return attempt(_edited(config, fields, graph.is_required, lambda _: None))[1]

    in_doubt = {
        f"{_pattern(leaf.path)} is {OPEN}": "a switch it depends on is not readable"
        for leaf in leaves(config)
        if None
        in {graph.is_read(config, leaf.path), graph.is_required(config, leaf.path)}
    }
    return in_doubt | {
        f"{field} is {kind}": what
        for kind, fields, effect in (
            (CHANGED, unread_fields(config, graph), effect_of_change),
            (LEFT_OUT, unneeded_fields(config, graph), effect_of_leaving_out),
        )
        for field, what in causes(fields, effect).items()
    }


def check_seed(seed: int) -> sweep.SeedResult:
    """Draw and check one seed; no error of one seed ends the check."""
    options: dict = {}
    try:
        drawn = shortened(sweep.draw_configuration(seed, sweep.worker_sample()))
        options = drawn.options
        config = load(drawn)
        try:
            before = run(config, drawn.forcing)
        except KeyboardInterrupt:
            raise
        except BaseException as error:  # for random_configuration_check.py to judge
            stopped = f"stops as it is: {sweep.describe_error(error)}"
            return sweep.SeedResult(seed, options, {}, stopped)
        failures = check_configuration(config, drawn.forcing, before)
        return sweep.SeedResult(seed, options, failures)
    except Exception as error:  # an error of this script, not of a run
        failures = {"check stopped": sweep.describe_error(error)}
        return sweep.SeedResult(seed, options, failures)


def main(arguments: list[str] | None = None) -> int:
    """Check a range of seeds; return 1 when the engine contradicts a field."""
    options = sweep.parse_arguments(__doc__.splitlines()[0], arguments, count=40)
    seeds = range(options.seed, options.seed + options.count)
    print(f"Seeds {seeds[0]} to {seeds[-1]}")
    contradicted = skipped = 0
    for result in sweep.check_seeds(seeds, options.jobs, check_seed):
        if result.doubtful:
            skipped += 1
            print(f"[skipped] seed {result.seed}: {result.doubtful}", flush=True)
        if not result.failures:
            continue
        contradicted += 1
        print(f"[X] seed {result.seed}: {result.options}")
        for check, detail in result.failures.items():
            print(f"    {check}: {detail}")
        print(
            "    repeat: python scripts/suews/read_conditions_check.py "
            f"--seed {result.seed} --count 1",
            flush=True,
        )
    print(
        f"{options.count} configurations: {contradicted} contradict a field, "
        f"{skipped} skipped"
    )
    return 1 if contradicted or skipped > options.count / 2 else 0


if __name__ == "__main__":
    sys.exit(main())
