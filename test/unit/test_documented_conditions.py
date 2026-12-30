"""The documentation says when a value is needed as the field itself says it.

``DOC_REQUIRED_WHEN`` holds the texts that the configuration reference prints
after "Required when". They are written by hand. The conditions that the rules and
the first pass use stand on the fields. These tests read from each text which
physics options, which of their choices and which surfaces it names, and compare
them with the condition of the field. A value that stands at each surface has one
text, so its condition has to be the same at each. The tests compare names only: not
the bounds, nor the words between the names, nor a name that the option does not have,
nor which of several ways to need a value a name belongs to.
"""

from __future__ import annotations

from collections.abc import Iterator, Mapping
import re
from typing import Any

import pytest

from supy.data_model.core.physics_written import WRITTEN_FORMS
from supy.data_model.validation.read_conditions import (
    ALWAYS,
    NEVER,
    compile_activation_graph,
)
from supy.data_model.validation.required_fields import (
    DOC_REQUIRED_WHEN,
    LAND_COVER_SURFACES,
)

pytestmark = [pytest.mark.unit, pytest.mark.contract("C-VALID")]

GRAPH = compile_activation_graph()
PHYSICS = "model.physics."

#: Needed only by some runs, null by default and without a text.
WITHOUT_TEXT = {
    "store_cap": "either it or store_max will do",
    "store_max": "either it or store_cap will do",
    "soil_observation": "a block; its description says when it is needed",
    "working_day": "the field that is given by day says when it is needed",
    "holiday": "the field that is given by day says when it is needed",
}


def _positions(model: str, field: str) -> list[str]:
    """Return where the *field* of a *model* or of its subclasses can be needed."""
    return [
        path
        for path, node in GRAPH.nodes.items()
        if node.name == field
        and model in {owner.__name__ for owner in node.owner.__mro__}
        and GRAPH.ways(path) != NEVER
    ]


def _sources(paths: list[str]) -> set[str]:
    """Return the values by which the run decides whether it needs *paths*."""
    return {
        source
        for path in paths
        for way in GRAPH.ways(path)
        for atom in way
        for source in atom.paths
    }


#: Each value that has a text, and those that the text or the field ties to areas.
#: The text of a day value points to the parameter given by day, whose own text
#: names the options.
DOCUMENTED = [
    pytest.param(model, field, id=f"{model}.{field}")
    for model, fields in DOC_REQUIRED_WHEN.items()
    if model != "DayProfile"
    for field in fields
]
BY_SURFACE = [
    pytest.param(model, field, id=f"{model}.{field}")
    for model, fields in DOC_REQUIRED_WHEN.items()
    if model != "DayProfile"
    for field, text in fields.items()
    if "sfr" in text
    or any(s.endswith(".sfr") for s in _sources(_positions(model, field)))
]

#: Values that the storage heat methods read differently for buildings.
APART_FOR_BUILDINGS = ("ThermalLayers", "OHMCoefficients")

#: By these words the text of a shared page gives buildings a condition of their own.
ONLY_FOR_BUILDINGS = "; for ``bldgs`` only when "

#: By these words it asks for the value of some surfaces wherever there are buildings.
AT_A_BUILT_SITE = "; at a site with buildings that of "


def _words(form: Any) -> Iterator[str]:
    """Return the words by which a configuration writes one choice of an option."""
    if isinstance(form, Mapping):
        for key, value in form.items():
            yield key
            yield from _words(value)
    else:
        yield str(form)


def _named_choices(text: str, option: str) -> frozenset[int]:
    """Return the choices of *option* that *text* names or does not rule out."""
    forms = {code: set(_words(form)) for code, form in WRITTEN_FORMS[option].items()}
    named: set[int] = set()
    for part in text.split(f"``{PHYSICS}")[1:]:
        name, _, rest = part.partition("``")
        if name != option:
            continue
        words = set(re.findall(r"``([^`]+)``", rest))
        chosen = {code for code, form in forms.items() if form & words}
        # "is not A", or "any method except A and B": the others are meant.
        excluded = re.search(r"\b(?:is not|except) ``(\w+)``", rest)
        if excluded and any(excluded[1] in form for form in forms.values()):
            chosen = set(forms) - chosen
        named |= chosen
    return frozenset(named)


@pytest.mark.parametrize(("model", "field"), DOCUMENTED)
def test_text_names_the_options_of_the_field(model: str, field: str) -> None:
    """The text names each physics option that decides, and no other."""
    # ARRANGE
    text = DOC_REQUIRED_WHEN[model][field]
    paths = _positions(model, field)
    expected = {s for s in _sources(paths) if s.startswith(PHYSICS)}
    if model == "StebbsProperties":
        # Its page is about STEBBS: the texts take for granted that it is on.
        expected.remove(f"{PHYSICS}stebbs.enabled")

    # ACT
    named = set(re.findall(rf"``({re.escape(PHYSICS)}[\w.]+)", text))

    # ASSERT
    assert paths
    assert named == expected


@pytest.mark.parametrize(("model", "field"), DOCUMENTED)
def test_text_names_the_choices_of_the_field(model: str, field: str) -> None:
    """For each option the text names the choices with which the value is needed."""
    # ARRANGE
    text = DOC_REQUIRED_WHEN[model][field]
    paths = _positions(model, field)

    for option in sorted(set(re.findall(rf"``{re.escape(PHYSICS)}(\w+)", text))):
        # ACT
        needed = frozenset().union(
            *(GRAPH.choices_that_need(path, f"{PHYSICS}{option}") for path in paths)
        )

        # ASSERT
        assert _named_choices(text, option) == needed, option


@pytest.mark.parametrize(("model", "field"), BY_SURFACE)
def test_text_names_the_surfaces_of_the_field(model: str, field: str) -> None:
    """The text lists the surfaces whose fraction decides, and no other."""
    # ARRANGE
    text = DOC_REQUIRED_WHEN[model][field]
    listed = {
        surface
        for surface in LAND_COVER_SURFACES
        if re.search(rf"``(land_cover\.)?{surface}(\.sfr[^`]*)?``", text)
        or "each surface with ``sfr`` above zero" in text
    }

    # ACT
    deciding = set()
    for path in _positions(model, field):
        own = re.search(r"\.land_cover\.(\w+)\.", path)
        fractions = {
            source.split(".")[-2]
            for source in _sources([path])
            if source.endswith(".sfr")
        }
        # Of the values of one surface the text speaks of that surface.
        deciding |= fractions & {own.group(1)} if own else fractions

    # ASSERT
    assert listed == deciding


def _at_a_surface(path: str) -> tuple[str, frozenset] | None:
    """Return the surface of *path* and its condition, which calls its values "own"."""
    own = re.search(r"\.land_cover\.(\w+)\.", path)
    if own is None:
        return None
    prefix = f"sites.*.properties.land_cover.{own[1]}."

    def renamed(paths: tuple[str, ...]) -> tuple[str, ...]:
        # A sum over several surfaces names them all, at each of them.
        return (paths[0].replace(prefix, "own "),) if len(paths) == 1 else paths

    return own[1], frozenset(
        frozenset((renamed(atom.paths), atom.op, atom.operand) for atom in way)
        for way in GRAPH.ways(path)
    )


def _apart_at_a_built_site(model: str, field: str) -> set[str]:
    """Return the surfaces whose value the text asks for wherever there are buildings."""
    _, _, built = DOC_REQUIRED_WHEN[model][field].partition(AT_A_BUILT_SITE)
    return set(re.findall(r"``(\w+)``", built))


@pytest.mark.parametrize(("model", "field"), DOCUMENTED)
def test_one_text_holds_at_each_surface(model: str, field: str) -> None:
    """A value is needed on the same condition at each surface that has it."""
    # ARRANGE
    apart = (
        model in APART_FOR_BUILDINGS
        or ONLY_FOR_BUILDINGS in DOC_REQUIRED_WHEN[model][field]
    )
    built = _apart_at_a_built_site(model, field)

    # ACT
    conditions = {
        condition
        for surface, condition in filter(
            None, map(_at_a_surface, _positions(model, field))
        )
        if surface not in built and (surface != "bldgs" or not apart)
    }

    # ASSERT
    assert len(conditions) <= 1


@pytest.mark.parametrize(
    ("model", "field"),
    [pair for pair in DOCUMENTED if _apart_at_a_built_site(*pair.values)],
)
def test_buildings_alone_ask_for_the_values_the_text_sets_apart(
    model: str, field: str
) -> None:
    """The area of the buildings is enough for them, whatever the options say."""
    # ARRANGE
    built = "sites.*.properties.land_cover.bldgs.sfr"

    for surface in _apart_at_a_built_site(model, field):
        # ACT
        ways = GRAPH.ways(f"sites.*.properties.land_cover.{surface}.{field}")

        # ASSERT
        assert any({atom.paths for atom in way} == {(built,)} for way in ways), surface


@pytest.mark.parametrize(
    "model", ["SurfaceProperties", "NonVegetatedSurfaceProperties"]
)
@pytest.mark.parametrize(
    "field", ["soil_depth", "soil_store_capacity", "saturated_hydraulic_conductivity"]
)
def test_shared_page_says_the_same_as_the_pages_of_the_surfaces(
    model: str, field: str
) -> None:
    """The soil of buildings has a condition of its own, in the words of their page."""
    # ACT
    others, bldgs = DOC_REQUIRED_WHEN[model][field].split(ONLY_FOR_BUILDINGS)

    # ASSERT
    assert DOC_REQUIRED_WHEN["BldgsProperties"][field].endswith(f"), and {bldgs}")
    paved = DOC_REQUIRED_WHEN["PavedProperties"][field]
    assert others.partition(")")[2] == paved.partition(")")[2]


@pytest.mark.parametrize(
    ("model", "sentence", "elsewhere", "bldgs"),
    [
        (
            "ThermalLayers",
            "``ehc`` and ``dyohm`` read those of every surface, ``dyohm_building`` "
            "those of ``bldgs`` only and ``stebbs`` those of every surface except "
            "``bldgs``",
            {5, 6, 7},
            {5, 6, 8},
        ),
        (
            "OHMCoefficients",
            "``bldgs`` is not read under ``stebbs``",
            {1, 6, 7, 8},
            {1, 6, 8},
        ),
    ],
)
def test_text_tells_buildings_from_other_surfaces(
    model: str, sentence: str, elsewhere: set[int], bldgs: set[int]
) -> None:
    """Storage heat methods read a value of buildings as the text says."""
    for field, text in DOC_REQUIRED_WHEN[model].items():
        # ACT
        needed = {
            path: (at[0], GRAPH.choices_that_need(path, f"{PHYSICS}storage_heat"))
            for path in _positions(model, field)
            if (at := _at_a_surface(path))
        }

        # ASSERT
        assert sentence in text
        assert {surface for surface, _ in needed.values()} == set(LAND_COVER_SURFACES)
        for path, (surface, choices) in needed.items():
            assert choices == (bldgs if surface == "bldgs" else elsewhere), path


def test_each_conditional_input_has_a_text() -> None:
    """A value that is null by default and that only some runs need has its text."""
    # ACT
    missing = {
        f"{node.owner.__name__}.{node.name}"
        for path, node in GRAPH.nodes.items()
        if GRAPH.ways(path) not in {ALWAYS, NEVER}
        and node.name != "ref"
        and node.owner.__name__ != "Reference"
        and node.name not in WITHOUT_TEXT
        and node.owner.model_fields[node.name].default is None
        and node.owner.model_fields[node.name].default_factory is None
        and node.name not in DOC_REQUIRED_WHEN.get(node.owner.__name__, {})
    }

    # ASSERT
    assert not missing


@pytest.mark.parametrize(
    ("path", "option", "choices"),
    [
        ("sites.*.properties.snow", "snow_use", {1}),
        ("sites.*.properties.z0m_in", "roughness_sublayer", {0, 2}),
        ("sites.*.properties.z0m_in", "roughness_length_momentum", {1}),
        ("sites.*.properties.land_cover.bldgs.ohm_coef", "storage_heat", {1, 6, 8}),
        ("sites.*.properties.lat", "storage_heat", set()),
    ],
)
def test_choices_that_need(path: str, option: str, choices: set[int]) -> None:
    """Listed and ruled out choices count alike, and tests in one way together."""
    # ACT / ASSERT
    assert GRAPH.choices_that_need(path, f"{PHYSICS}{option}") == choices
