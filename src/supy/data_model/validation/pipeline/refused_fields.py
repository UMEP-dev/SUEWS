"""Find the missing-value errors that a refused field kept back (gh#3158).

The model asks which values a site needs only once every field reads. One
refused field, such as an unknown name in an unrelated block, therefore hides
the errors for missing values, and only the structure check's warnings are
left. :func:`missing_values_behind` sets the refused fields aside in a copy and
asks again.

A field set aside is not a field left out: the user wrote something, and what
they meant is not known. A finding is kept only if it holds whatever that was.
"""

from __future__ import annotations

from collections.abc import Callable, Collection, Iterator, Mapping, Sequence
from copy import deepcopy
from functools import lru_cache
import logging
import re
from typing import Any

from pydantic import ValidationError

from ...core._yaml_io import detached_copy
from ...core.physics_families import (
    PHYSICS_PUBLIC_KEY_ALIASES,
    preferred_physics_name,
    public_model_physics_key,
)
from ..normalise import normalise_config
from ..problem_codes import ABSENT_FIELD_CODES
from ..read_conditions import compile_activation_graph, pattern_of
from ..source_values import source_view
from .report_schema import SEVERITY_ERROR, Issue

logger_supy = logging.getLogger("SuPy.data_model.validation")

#: Setting a field aside can bring up a refusal that it hid (an outdated name
#: whose value is also wrong), so the model is asked again a few times.
_MAX_ATTEMPTS = 5

#: Physics options that decide whether a value is needed without being part of
#: the read conditions, with the codes of their choices
#: (``required_fields._LAI_MODELLED`` and ``_PROVIDED_FAI``).
_OPTIONS_OUTSIDE_READ_CONDITIONS = {
    "laimethod": (0, 1),
    "frontal_area_index": (0, 1),
}

#: The one rule whose demand on a value hangs on other values that are neither
#: switches nor fractions: a missing or ``-999`` biogenic coefficient of one
#: surface makes the model read the enhancement coefficients of another.
_RULE_WITH_DECIDING_VALUES = "active_scheme_nulls"

_SITE_BLOCKS = ("properties", "land_cover")
_PHYSICS = "model.physics"

#: A site identifier no user writes, for a site that has none of its own.
_FREE_GRIDIV = 1_000_000_000

Trail = list[tuple[Any, Any, str]]
Ask = Callable[[dict[str, Any]], tuple[list[Issue], list[Mapping[str, Any]]]]


@lru_cache(maxsize=1)
def _blocks() -> dict[str, tuple[str, ...]]:
    """Return the names of the fields in each block of the schema, by pattern."""
    children: dict[str, list[str]] = {}
    for pattern in compile_activation_graph().nodes:
        parent, _, name = pattern.rpartition(".")
        children.setdefault(parent.removesuffix(".*"), []).append(name)
    return {block: tuple(names) for block, names in children.items()}


@lru_cache(maxsize=1)
def _deciding_values() -> frozenset[str]:
    """Return the patterns of the values :data:`_RULE_WITH_DECIDING_VALUES` hangs on."""
    from ..catalogue import (  # ruff: ignore[import-outside-top-level]
        RulesRegistry,
    )

    rule = RulesRegistry.get_metadata(_RULE_WITH_DECIDING_VALUES)
    judged = {*rule.judges_alone, *rule.judges_together}
    return frozenset(
        path
        for path in rule.reads
        if ".land_cover." in path and not path.endswith(".sfr") and path not in judged
    )


def _is_block(value: Any) -> bool:
    """Return whether *value* is written as a block or a list, not as one value."""
    if isinstance(value, Mapping):
        return "value" not in value
    return isinstance(value, list)


def _option_name(key: Any) -> Any:
    """Return the field name of a physics option from any of its public names."""
    return PHYSICS_PUBLIC_KEY_ALIASES.get(key, key)


def _find_key(node: Mapping[Any, Any], part: Any) -> Any:
    """Return the key of *node* that pydantic names as *part*, or None."""
    if isinstance(part, str) and part in node:
        return part
    for key in node:
        if str(key) == str(part) or _option_name(key) == part:
            return key
    return None


def _trail(document: Any, loc: Sequence[Any]) -> tuple[Trail, bool]:
    """Follow a pydantic error location through *document*.

    Gives one ``(container, key, path)`` for each level found, and whether the
    last part of *loc* was among them. Parts that name no key, such as the
    member of a union that pydantic tried, are passed over.
    """
    trail: Trail = []
    node, path, found = document, "", False
    for part in loc:
        found = False
        if isinstance(node, Mapping):
            key = _find_key(node, part)
            if key is None and part not in node:
                continue
            path = f"{path}.{key}" if path else str(key)
        elif isinstance(node, list):
            key = part
            if not isinstance(key, int) or not 0 <= key < len(node):
                continue
            path = f"{path}[{key}]"
        else:
            break
        trail.append((node, key, path))
        node, found = node[key], True
    return trail, found


class _ReadableCopy:
    """A copy of a document that loses the fields the model refused.

    It records what the copy cannot speak for: blocks (:attr:`undecided`),
    values that are written under another name (:attr:`written`), physics
    options (:attr:`options`), surface fractions (:attr:`fractions`) and the
    values that another demand hangs on (:attr:`deciding`).
    """

    def __init__(self, document: Mapping[str, Any]) -> None:
        self.document = detached_copy(document)
        self.undecided: set[str] = set()
        self.written: set[str] = set()
        self.options: set[str] = set()
        self.fractions: dict[int, list[str]] = {}
        self.deciding: set[str] = set()

    def set_aside(self, errors: Sequence[Mapping[str, Any]]) -> bool:
        """Take the fields that *errors* name out of the copy.

        Returns False when that changes nothing, so that asking again would
        only give the same errors.
        """
        targets: dict[str, tuple[Any, Any, bool]] = {}
        root_names = False
        for err in errors:
            unknown = err.get("type") == "extra_forbidden"
            loc = err.get("loc", ())
            if not loc:
                root_names = True
            if not loc or err.get("type") == "missing":
                continue
            trail, found = _trail(self.document, loc)
            if not trail or (unknown and not found):
                continue
            container, key, path = self._whole_field(trail, unknown=unknown)
            targets[path] = (container, key, unknown)
        changed = root_names and self._drop_unknown_root_names()
        for path, (container, key, unknown) in targets.items():
            changed = self._remove(container, key, path, unknown=unknown) or changed
        return changed

    @staticmethod
    def _whole_field(trail: Trail, *, unknown: bool) -> tuple[Any, Any, str]:
        """Return the entry of *trail* that has to go for the refusal to go."""
        paths = [path for _, _, path in trail]
        if len(trail) > 2 and paths[1] == _PHYSICS and trail[2][1] != "stebbs":
            return trail[2]
        last = len(trail) - 1
        while last > 0:
            container, key, _ = trail[last]
            in_wrapper = key == "value" and not unknown
            # A refused entry takes its whole list along, but for a site.
            in_list = isinstance(container, list) and paths[last - 1] != "sites"
            if not (in_wrapper or in_list):
                break
            last -= 1
        return trail[last]

    def _drop_unknown_root_names(self) -> bool:
        from ...core.config import (  # ruff: ignore[import-outside-top-level]
            SUEWSConfig,
        )

        unknown = [
            key
            for key in self.document
            if key not in SUEWSConfig.model_fields and not str(key).startswith("_")
        ]
        for key in unknown:
            self._note_unknown_name(self.document, "", self.document.pop(key))
        return bool(unknown)

    def _remove(self, container: Any, key: Any, path: str, *, unknown: bool) -> bool:
        from ...core.config import (  # ruff: ignore[import-outside-top-level]
            _legacy_yaml_key_suggestion,
        )

        if isinstance(container, list):
            return self._replace_site(container, key)
        value = container.pop(key)
        parent = path[: -len(str(key)) - 1]
        if unknown:
            current = _legacy_yaml_key_suggestion(key)
            if current is None:
                self._note_unknown_name(container, parent, value)
            elif current not in container:
                container[current] = value
                self.written.add(f"{parent}.{current}")
            return True
        if key == "properties" and isinstance(value, dict) and "timezone" in value:
            # The check on the time zone is reported for the block around it.
            del value["timezone"]
            container[key] = value
            return True
        if key == "gridiv":
            container[key] = _FREE_GRIDIV + int(re.findall(r"\d+", parent)[0])
        self._note_unknown_value(path)
        return True

    def _replace_site(self, sites: list[Any], index: int) -> bool:
        """Put a readable site in the place of a refused one, so the others keep theirs."""
        model = next(
            (
                site
                for i, site in enumerate(sites)
                if i != index and isinstance(site, dict)
            ),
            None,
        )
        if model is None:
            return False
        sites[index] = {**deepcopy(model), "gridiv": _FREE_GRIDIV + index}
        self.undecided.add(f"sites[{index}]")
        return True

    def _note_unknown_value(self, path: str) -> None:
        """Record what cannot be told once the value or block at *path* is not known."""
        parent, _, name = path.rpartition(".")
        pattern = pattern_of(path)
        if any(f"{known}.".startswith(f"{pattern}.") for known in _deciding_values()):
            self.deciding.add(path.partition(".")[0])
        if name in _SITE_BLOCKS:
            # Without the fractions, nothing in the site is known to be needed.
            self.undecided.add(path.partition(".")[0])
        elif parent.endswith(".land_cover") and name in _surfaces():
            self._note_unknown_fraction(path)
        elif name == "sfr" and parent.rpartition(".")[2] in _surfaces():
            self._note_unknown_fraction(parent)
        elif path in {"model", _PHYSICS}:
            self.options.update(_blocks()[_PHYSICS])
        elif parent == _PHYSICS:
            self.options.add(_option_name(name))

    def _note_unknown_fraction(self, surface_path: str) -> None:
        self.undecided.add(surface_path)
        site = int(re.findall(r"\d+", surface_path)[0])
        names = self.fractions.setdefault(site, [])
        name = surface_path.rpartition(".")[2]
        if name not in names:
            names.append(name)

    def _note_unknown_name(self, container: Any, parent: str, value: Any) -> None:
        """Record what an unknown name may stand for: a field its block lacks.

        A name that holds a block may be the misspelt name of a block, any
        other the misspelt name of a fraction or of a physics option.
        """
        blocks = _blocks()
        in_physics = parent == _PHYSICS
        pattern = pattern_of(parent).removesuffix(".*") if parent else ""
        present = {_option_name(key) if in_physics else key for key in container}
        for name in blocks.get(pattern, ()):
            if name in present or name == "ref":
                continue
            path = f"{parent}.{name}" if parent else name
            if pattern_of(path) in blocks:
                if _is_block(value):
                    self.undecided.add(path)
                    self._note_unknown_value(path)
            elif in_physics or name == "sfr":
                self._note_unknown_value(path)

    def readings(self) -> Iterator[dict[str, Any]]:
        """Yield the copy once for each thing the unknown entries may have meant.

        One reading is enough to find what the model asks for. Whatever it
        asks for has to stand in all of them.
        """
        count = max([1, *(len(names) for names in self.fractions.values())])
        if not self.options.isdisjoint(_OPTIONS_OUTSIDE_READ_CONDITIONS):
            count = max(count, 2)
        for n in range(count):
            document = detached_copy(self.document)
            self._choose_options(document, n)
            self._fill_fractions(document, n)
            yield document

    def _choose_options(self, document: dict[str, Any], n: int) -> None:
        """Choose the unknown options that the read conditions do not know."""
        for name, codes in _OPTIONS_OUTSIDE_READ_CONDITIONS.items():
            if name not in self.options:
                continue
            physics = document.setdefault("model", {}).setdefault("physics", {})
            for key in [key for key in physics if _option_name(key) == name]:
                del physics[key]
            code = codes[n % len(codes)]
            physics[public_model_physics_key(name)] = preferred_physics_name(name, code)

    def _fill_fractions(self, document: dict[str, Any], n: int) -> None:
        """Give one surface without a readable fraction what the others leave.

        The default fraction would stand in for it otherwise, and a sum other
        than 1 would stop the model before it asks for every value.
        """
        if not self.fractions:
            return
        view = source_view(document)
        for site, names in self.fractions.items():
            land_cover = document["sites"][site]["properties"]["land_cover"]
            known = view["sites"][site]["properties"]["land_cover"]
            taken = [known[name]["sfr"] for name in _surfaces() if name not in names]
            left = max(0.0, 1.0 - sum(v for v in taken if isinstance(v, (int, float))))
            for name in names:
                if not isinstance(land_cover.get(name), dict):
                    land_cover[name] = {}
                land_cover[name]["sfr"] = left if name == names[n % len(names)] else 0.0

    def speaks_for(self, issue: Issue) -> bool:
        """Return whether what *issue* finds in the copy also holds for the document."""
        path = issue.yaml_path or ""
        if (
            issue.rule_id == _RULE_WITH_DECIDING_VALUES
            and path.partition(".")[0] in self.deciding
        ):
            return False
        return path not in self.written and not any(
            path == block or path.startswith(f"{block}.") for block in self.undecided
        )

    def needs(self, paths: Collection[str]) -> set[str]:
        """Return those of *paths* that are needed whatever the unknown options are."""
        graph = compile_activation_graph()
        unknown = {f"{_PHYSICS}.{name}" for name in self.options} & set(graph.sources)
        if not unknown:
            return set(paths)
        # The switches as the structure check reads them, one value for each.
        view = source_view(normalise_config(self.document).data)
        physics = view["model"]["physics"]
        for path in unknown:
            physics[path.rpartition(".")[2]] = None
        return {
            path
            for path in paths
            if pattern_of(path) not in graph.nodes or graph.is_required(view, path)
        }


@lru_cache(maxsize=1)
def _surfaces() -> tuple[str, ...]:
    from ...core.config import (  # ruff: ignore[import-outside-top-level]
        _LAND_COVER_SURFACE_TYPES,
    )

    return tuple(name for name, _ in _LAND_COVER_SURFACE_TYPES)


def _rule_findings(err: Mapping[str, Any]) -> Sequence[Any]:
    """Return the findings of a check that ran on a model whose fields all read."""
    from ...core.field_errors import (  # ruff: ignore[import-outside-top-level]
        StructuredRuleError,
    )

    cause = err.get("ctx", {}).get("error")
    return cause.findings if isinstance(cause, StructuredRuleError) else ()


def _ask(
    document: dict[str, Any], *, yaml_path: str | None, entry_prepared: bool
) -> tuple[list[Issue], list[Mapping[str, Any]]]:
    """Return what the model says about *document*: its findings, and its refusals.

    Loading asks for some of the values, the handoff to the engine for the
    others.
    """
    from ...core.config import SUEWSConfig  # ruff: ignore[import-outside-top-level]
    from ..readiness import (  # ruff: ignore[import-outside-top-level]
        _check_config_engine_contract,
    )
    from .consistency_checks import (  # ruff: ignore[import-outside-top-level]
        pydantic_envelope_error,
    )

    try:
        prepared, _ = SUEWSConfig._prepare_raw_input(
            document, yaml_path=yaml_path, _entry_prepared=entry_prepared
        )
        config = SUEWSConfig._validate_raw_mapping(prepared)
        return _check_config_engine_contract(config, None), []
    except ValidationError as exc:
        errors = exc.errors()
    refused = [err for err in errors if not _rule_findings(err)]
    found = [
        Issue(
            phase="C",
            severity=SEVERITY_ERROR,
            code=finding.code,
            _envelope_error=pydantic_envelope_error(err["type"]),
            message=finding.message,
            yaml_path=finding.path,
            site_index=finding.site_index,
            category="CONFIG_CONSISTENCY",
            verdict="needs_input",
            rule_id=finding.rule_id,
        )
        for err in errors
        for finding in _rule_findings(err)
    ]
    return found, refused


def missing_values_behind(
    document: dict[str, Any],
    refusal: ValidationError,
    missing_paths: Collection[str],
    *,
    yaml_path: str | None,
    entry_prepared: bool,
) -> list[Issue]:
    """Return the missing-value errors that a refused field kept back.

    Only the *missing_paths* that the structure check named in the document as
    written are kept, because setting a field aside can itself make another
    value look missing.
    """
    refused = [err for err in refusal.errors() if not _rule_findings(err)]
    if not missing_paths or not refused:
        return []
    readable = _ReadableCopy(document)

    def ask(candidate: dict[str, Any]) -> tuple[list[Issue], list[Mapping[str, Any]]]:
        found, still_refused = _ask(
            candidate, yaml_path=yaml_path, entry_prepared=entry_prepared
        )
        absent = [
            issue
            for issue in found
            if issue.code in ABSENT_FIELD_CODES
            and issue.yaml_path in missing_paths
            and readable.speaks_for(issue)
        ]
        return absent, still_refused

    try:
        return _findings_of(readable, refused, ask)
    except (ValueError, TypeError, AttributeError, KeyError):
        # The document is refused already; the copy only adds to that report.
        logger_supy.debug(
            "The copy without refused fields did not build", exc_info=True
        )
        return []


def _findings_of(
    readable: _ReadableCopy, refused: list[Mapping[str, Any]], ask: Ask
) -> list[Issue]:
    """Set the *refused* fields aside until the model reads the rest, then ask it."""
    for _ in range(_MAX_ATTEMPTS):
        if not readable.set_aside(refused):
            return []
        first, *others = readable.readings()
        found, refused = ask(first)
        if not refused:
            break
    else:
        return []
    needed = readable.needs({issue.yaml_path for issue in found})
    for other in others:
        if needed:
            issues, _ = ask(other)
            needed &= {issue.yaml_path for issue in issues}
    return [issue for issue in found if issue.yaml_path in needed]
