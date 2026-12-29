"""The options that start processes, and the processes that always run."""

from __future__ import annotations

import ast
from enum import Enum
import inspect
import pickle

from pydantic import BaseModel
import pytest

from supy.data_model.core import model
from supy.data_model.core.model import ModelPhysics
from supy.data_model.core.provides_to import (
    Process,
    always_runs,
    owns,
    starts,
)
from supy.data_model.core.read_when import (
    EHC_SURFACE_COUPLING,
    EMISSIONS,
    LAI_METHOD,
    NET_RADIATION,
    NON_WATER_SURFACES,
    ROUGHNESS_SUBLAYER,
    SNOW_USE,
    SOIL_MOISTURE,
    SPARTACUS_NET_RADIATION,
    STEBBS_ENABLED,
    STORAGE_HEAT,
    WATER_USE,
    always,
    any_surface_present,
    emissions_family,
    emissions_heat,
    f32,
    gt,
    is_in,
    land_cover_sfr,
    lt,
    not_in,
    read_when,
)
from supy.data_model.doc_utils import ModelDocExtractor
from supy.data_model.validation.condition_logic import (
    allowed_values,
    compare_conditions,
)
from supy.data_model.validation.provisions import PROCESSES, collect_processes
from supy.data_model.validation.read_conditions import (
    ReadConditionError,
    _parse,  # ruff: ignore[import-private-name]
    _resolve,  # ruff: ignore[import-private-name]
    compile_activation_graph,
)

pytestmark = [pytest.mark.unit, pytest.mark.cfg, pytest.mark.contract("C-VALID")]


# --- a small model with two schemes and one true/false switch -----------------------

BLDGS = gt(land_cover_sfr("bldgs"), 0.0)
STORAGE = Process("storage_heat", "Storing", ("model:store",), ())


def _process(name, *also_needs, **given):
    return Process(name, "Something", ("model:do",), (), also_needs=also_needs, **given)


def _physics(*owned, always=(), observed=(), ohm=(), ehc=(), snow=(), stebbs=()):
    """Return settings whose storage heat scheme owns *owned* and starts the rest."""

    @owns(*owned)
    @starts(OBSERVED=observed, OHM=ohm, EHC=ehc)
    class Heat(Enum):
        OBSERVED = 0
        OHM = 1
        EHC = 5

    @starts(DISABLED=[], ENABLED=snow)
    class Snow(Enum):
        DISABLED = 0
        ENABLED = 1

    @starts(enabled=stebbs)
    class Stebbs(BaseModel):
        enabled: bool = False
        note: str = ""

    @always_runs(STORAGE, *always)
    class Physics(BaseModel):
        storage_heat: Heat = Heat.OBSERVED
        snow_use: Snow = Snow.DISABLED
        stebbs: Stebbs = Stebbs()

    return Physics


def _collected(physics):
    return collect_processes(physics, "model.physics")


def _runs(name, physics):
    return _collected(physics)[name].runs_when


OHM = _process("storage_heat.ohm")
OHM_PART = _process("storage_heat.ohm.part")


@pytest.mark.parametrize(
    ("physics", "expected"),
    [
        (_physics(OHM, ohm=[OHM.name]), read_when(is_in(STORAGE_HEAT, "ohm"))),
        (
            _physics(OHM, ohm=[OHM.name], ehc=[OHM.name]),
            read_when(is_in(STORAGE_HEAT, "ohm", "ehc")),
        ),
        (
            _physics(OHM, ohm=[OHM.name], snow=[OHM.name]),
            read_when(is_in(STORAGE_HEAT, "ohm"), is_in(SNOW_USE, "enabled")),
        ),
        (_physics(OHM, stebbs=[OHM.name]), read_when(is_in(STEBBS_ENABLED, True))),
        (
            _physics(_process(OHM.name, not_in(SNOW_USE, "enabled")), ehc=[OHM.name]),
            read_when([is_in(STORAGE_HEAT, "ehc"), is_in(SNOW_USE, "disabled")]),
        ),
    ],
)
def test_a_process_runs_with_the_options_that_start_it(physics, expected):
    assert _runs(OHM.name, physics) == expected


def test_a_part_runs_only_where_the_whole_does():
    physics = _physics(OHM, OHM_PART, ohm=[OHM.name], snow=[OHM_PART.name])
    ((snow, heat),) = _runs(OHM_PART.name, physics)["any_of"]
    assert (snow, heat) == (is_in(SNOW_USE, "enabled"), is_in(STORAGE_HEAT, "ohm"))


def test_a_process_of_the_common_list_always_runs():
    assert _runs("storage_heat", _physics(OHM, ohm=[OHM.name])) == always()


# --- what is refused ------------------------------------------------------------------


@pytest.mark.parametrize(
    ("physics", "message"),
    [
        pytest.param(_physics(OHM), "no option starts it", id="started by nobody"),
        pytest.param(
            _physics(ohm=["storage_heat"]),
            "'storage_heat', which is among the processes that always run",
            id="started and always",
        ),
        pytest.param(
            _physics(OHM, ohm=[OHM.name], always=[OHM]),
            "declared twice: in the processes that always run and in Heat",
            id="owned and always",
        ),
        pytest.param(
            _physics(OHM, OHM, ohm=[OHM.name]), "declared twice", id="owned twice"
        ),
        pytest.param(
            _physics(OHM, ohm=["storage_heat.omh"]),
            r"Heat\.OHM starts no process 'storage_heat\.omh'; "
            r"did you mean 'storage_heat\.ohm'",
            id="misspelt",
        ),
        pytest.param(
            _physics(ohm=["frost"]),
            r"starts no process 'frost'; core\.model declares them",
            id="never declared",
        ),
        pytest.param(
            _physics(_process(OHM.name, runs_when=read_when(BLDGS)), ohm=[OHM.name]),
            "leave runs_when out",
            id="says when it runs",
        ),
        pytest.param(
            _physics(always=[_process("frost", runs_when=read_when(BLDGS))]),
            "leave runs_when out",
            id="always, but says when it runs",
        ),
        pytest.param(
            _physics(_process(OHM.name, BLDGS), ohm=[OHM.name]),
            r"An area .* belongs on the fields .*goes_into\('storage_heat\.ohm', when=",
            id="needs an area",
        ),
        pytest.param(
            _physics(
                _process(
                    OHM.name,
                    gt([land_cover_sfr("evetr"), land_cover_sfr("dectr")], 0.0),
                ),
                ohm=[OHM.name],
            ),
            r"An area .* belongs on the fields",
            id="needs a sum of areas",
        ),
        pytest.param(
            _physics(_process(OHM.name, is_in(STORAGE_HEAT, "ohm")), ohm=[OHM.name]),
            "say that already",
            id="needs what its option says",
        ),
        pytest.param(
            _physics(
                OHM,
                _process(OHM_PART.name, is_in(STORAGE_HEAT, "ohm")),
                ohm=[OHM.name],
                snow=[OHM_PART.name],
            ),
            "say that already",
            id="needs what its name says",
        ),
        pytest.param(
            _physics(
                _process(OHM.name, is_in(SNOW_USE, "enabled", "disabled")),
                ohm=[OHM.name],
            ),
            "accepts every choice",
            id="needs nothing",
        ),
        pytest.param(
            _physics(
                _process(OHM.name, {"path": SNOW_USE, "in": ["melting"]}),
                ohm=[OHM.name],
            ),
            "no choice 'melting'",
            id="needs an unknown choice",
        ),
        pytest.param(
            _physics(
                _process(OHM.name, *[is_in(SNOW_USE, "enabled")] * 2), ohm=[OHM.name]
            ),
            "twice",
            id="needs the same twice",
        ),
        pytest.param(
            _physics(OHM, OHM_PART, ohm=[OHM.name], ehc=[OHM_PART.name]),
            "'ehc' starts 'storage_heat.ohm.part', a part of 'storage_heat.ohm', "
            "which never runs with it",
            id="a part without the whole",
        ),
        pytest.param(
            _physics(OHM, ohm=[OHM.name], always=[OHM_PART]),
            "a part of 'storage_heat.ohm', which does not",
            id="a part that always runs",
        ),
        pytest.param(
            _physics(ohm="storage_heat"), "needs a list", id="a name for a list"
        ),
        pytest.param(
            _physics(OHM, ohm=[OHM.name, OHM.name]),
            "needs a list of different processes",
            id="a process twice",
        ),
    ],
)
def test_what_does_not_fit_together_is_refused(physics, message):
    with pytest.raises(ReadConditionError, match=message):
        _collected(physics)


@pytest.mark.parametrize(
    ("declare", "message"),
    [
        (starts(OBSERVED=[], OHM=[]), r"Heat\.NEW: .* add NEW=\[\.\.\.\]"),
        (starts(OBSERVED=[], OHM=[], NEU=[], NEW=[]), "did you mean 'NEW'"),
        (
            starts(OBSERVED=[], OHM=[], NEW=["storage_heat.new"]),
            r"Heat\.NEW .* no name in physics_families",
        ),
    ],
)
def test_a_new_option_has_to_say_what_it_starts(declare, message):
    @owns(_process("storage_heat.new"))
    @declare
    class Heat(Enum):
        OBSERVED = 0
        OHM = 1
        NEW = 99

    class Physics(BaseModel):
        storage_heat: Heat = Heat.OBSERVED

    with pytest.raises(ReadConditionError, match=message):
        _collected(Physics)


def test_only_a_switch_of_a_class_can_start_something():
    @starts(note=["storage_heat"])
    class Stebbs(BaseModel):
        enabled: bool = False
        note: str = ""

    class Physics(BaseModel):
        stebbs: Stebbs = Stebbs()

    with pytest.raises(ReadConditionError, match=r"Stebbs\.note: @starts names it"):
        _collected(Physics)


# --- the schemes of the data model ----------------------------------------------------

MARKS = {"_starts", "_owns", "_always_runs"}
DECLARED = [
    cls
    for _, cls in inspect.getmembers(model, inspect.isclass)
    if MARKS & set(vars(cls))
    and (
        cls.__module__ == model.__name__
        or cls.__module__.startswith(f"{model.__package__}.physics_")
    )
]


def _without_decorators(cls: type[Enum]) -> type[Enum]:
    """Return the option class as its source gives it without any decorator."""
    (node,) = ast.parse(inspect.getsource(cls)).body
    node.decorator_list = []
    names = {"Enum": Enum, "__name__": cls.__module__}
    # The text is the source of the package itself.
    exec(compile(ast.Module([node], []), cls.__module__, "exec"), names)
    return names[cls.__name__]


@pytest.mark.parametrize(
    "cls",
    [c for c in DECLARED if issubclass(c, Enum)],
    ids=lambda c: c.__name__,
)
def test_the_declarations_leave_the_options_as_they_are(cls):
    plain = _without_decorators(cls)
    assert cls.__doc__ == plain.__doc__
    assert cls.__bases__ == (Enum,)
    assert set(vars(cls)) - set(vars(plain)) in ({"_starts"}, {"_starts", "_owns"})
    assert dir(cls) == dir(plain)

    def internal(option):
        return getattr(option, "_internal", None)

    def seen(options):
        return [
            (o.name, o.value, type(o.value), int(o), repr(o), str(o), internal(o))
            for o in options
        ]

    assert seen(cls) == seen(plain)
    assert list(cls.__members__) == list(plain.__members__)
    for option in cls:
        assert cls(option.value) is option is cls[option.name]
        # The bytes are made here, so loading them is safe.
        assert pickle.loads(pickle.dumps(option)) is option


def test_the_canopy_condition_lives_on_the_inputs():
    assert not hasattr(model.RSLMethod, "_owns")
    assert model.RSLMethod._starts == {"MOST": [], "HF08": [], "VARIABLE": []}


def test_the_declarations_do_not_show_in_the_schema():
    for cls in (model.StebbsPhysics, ModelPhysics):
        assert cls in DECLARED
        assert not MARKS & {*cls.model_fields, *cls.__private_attributes__}
        settings = cls()
        assert cls(**settings.model_dump()) == settings
        for shown in (
            cls.model_json_schema(),
            settings.model_dump(),
            ModelDocExtractor().extract_all_models(),
        ):
            assert "suews_phys_snow.f95" not in str(shown)
            assert not any(mark in str(shown) for mark in MARKS)


#: Where some of the processes run, read in the driver and not in the declarations.
_SPARTACUS = is_in(NET_RADIATION, *SPARTACUS_NET_RADIATION)
_NARP = not_in(NET_RADIATION, "observed", *SPARTACUS_NET_RADIATION)
_SNOW = is_in(SNOW_USE, "enabled")
_OHM = is_in(STORAGE_HEAT, "ohm", "dyohm", "stebbs", "dyohm_building")
_EHC = is_in(STORAGE_HEAT, "ehc")
_STEBBS = is_in(STEBBS_ENABLED, True)


def _heat(*digits):
    """The emission methods whose code ends with one of *digits*."""
    return is_in(EMISSIONS, *emissions_heat(*digits))


_CO2 = is_in(EMISSIONS, *emissions_family(1, 2, 3, 4))


def _compiled(graph, raw):
    return _resolve(graph.root, _parse(raw, "test"), "", "test")


@pytest.mark.parametrize(
    ("name", "expected"),
    [
        ("net_radiation.narp", read_when(_NARP, _SNOW)),
        ("storage_heat.ohm", read_when(_OHM)),
        (
            "storage_heat.ehc.implicit",
            read_when([_EHC, is_in(EHC_SURFACE_COUPLING, "implicit")]),
        ),
        (
            "surface_water.facets",
            read_when([_EHC, _SPARTACUS, is_in(SNOW_USE, "disabled")]),
        ),
        ("snow", read_when(_SNOW)),
        ("soil_moisture", always()),
        ("stebbs", read_when(_STEBBS)),
        ("anthropogenic_heat.l11", read_when(_heat(1, 4))),
        ("anthropogenic_heat.j11", read_when(_heat(2, 5))),
        ("anthropogenic_heat.l11_updated", read_when(_heat(3, 6))),
        ("anthropogenic_heat.detailed", read_when(_heat(4, 5, 6))),
        ("anthropogenic_co2", read_when(_CO2)),
        ("biogenic_co2", read_when(_CO2)),
        ("water_use.modelled", read_when(is_in(WATER_USE, "modelled"))),
        ("soil_moisture.observed", read_when(is_in(SOIL_MOISTURE, "observed"))),
        ("leaf_area.growth", read_when(is_in(LAI_METHOD, "modelled"))),
        ("roughness_sublayer", always()),
        ("beers", always()),
        ("drainage", always()),
    ],
)
def test_the_derived_conditions_are_those_of_the_driver(name, expected):
    graph = compile_activation_graph()
    found = compare_conditions(
        graph.provisions.runs[name],
        _compiled(graph, expected),
        lambda path, atom: allowed_values(graph, path, atom),
    )
    assert found.relation == "equal", found


#: Where the variable method follows the buildings and trees (``RSLProfile``).
_ENOUGH_CANOPY = [
    gt([land_cover_sfr(s) for s in ("bldgs", "evetr", "dectr")], f32(0.1)),
    lt(land_cover_sfr("bldgs"), f32(0.68)),
]


@pytest.mark.parametrize(
    ("name", "source", "expected"),
    [
        (
            "snow",
            "sites.*.properties.snow.ohm_coef.winter_wet.a1",
            read_when([_OHM, _SNOW]),
        ),
        ("stebbs", "model.physics.stebbs.capacitance", read_when(_STEBBS)),
        (
            "stebbs",
            "sites.*.properties.building_archetype.emissivity_roof_external",
            read_when(_STEBBS),
        ),
        (
            "stebbs",
            "sites.*.properties.stebbs.temperature_mains_water",
            read_when(_STEBBS),
        ),
        (
            "stebbs",
            "sites.*.properties.stebbs.temperature_air_indoor_initial",
            read_when(_STEBBS),
        ),
        (
            "soil_moisture",
            "sites.*.properties.surfacearea",
            read_when(
                *(
                    [is_in(SNOW_USE, "disabled"), gt(land_cover_sfr(surface), 0.0)]
                    for surface in NON_WATER_SURFACES
                )
            ),
        ),
        (
            "roughness_sublayer",
            "sites.*.properties.h_std",
            read_when(
                is_in(ROUGHNESS_SUBLAYER, "hf08"),
                [is_in(ROUGHNESS_SUBLAYER, "variable"), *_ENOUGH_CANOPY],
            ),
        ),
    ],
)
def test_the_driver_conditions_of_parts_now_on_their_inputs(name, source, expected):
    graph = compile_activation_graph()
    (link,) = [
        edge
        for edge in graph.provisions.by_target[name]
        if edge.kind == "value" and edge.source == source
    ]
    found = compare_conditions(
        link.condition,
        _compiled(graph, expected),
        lambda path, atom: allowed_values(graph, path, atom),
    )
    assert found.relation == "equal", found


def test_the_building_switch_starts_the_whole_building_model():
    assert model.StebbsPhysics._starts == {"enabled": ["stebbs"]}


@pytest.mark.parametrize(
    ("name", "area", "fields"),
    [
        ("beers", any_surface_present("bldgs"), None),
        ("drainage", any_surface_present(*NON_WATER_SURFACES), None),
        ("surface_water.facets", any_surface_present("bldgs"), None),
        (
            "snow",
            any_surface_present("paved", "bldgs"),
            (
                "snow_depth_limit_paved",
                "snow_depth_limit_building",
                "snow_profile_24hr.working_day",
                "snow_profile_24hr.holiday",
            ),
        ),
        ("snow", any_surface_present(*NON_WATER_SURFACES), ("snowpack_limit",)),
        (
            "soil_moisture",
            any_surface_present(*NON_WATER_SURFACES),
            ("surfacearea", "soil_depth", "saturated_hydraulic_conductivity"),
        ),
        (
            "roughness_sublayer",
            read_when(is_in(ROUGHNESS_SUBLAYER, "hf08"), _ENOUGH_CANOPY),
            ("surfacearea", "n_buildings", "h_std"),
        ),
    ],
)
def test_the_area_stands_on_every_field_of_a_process_that_has_none(name, area, fields):
    """The process no longer says it, so a field without it would claim too much."""
    graph = compile_activation_graph()
    area = _compiled(graph, area)
    links = [e for e in graph.provisions.by_target[name] if e.kind == "value"]
    # Some fields now also feed the same process without an area test.
    if fields:
        links = [link for link in links if link.source.endswith(fields)]
        assert all(
            any(link.source.endswith(field) for link in links) for field in fields
        )
    assert links
    for link in links:
        found = compare_conditions(
            link.condition, area, lambda path, atom: allowed_values(graph, path, atom)
        )
        assert found.relation in {"equal", "narrower"}, (link.source, found)


def test_every_process_says_what_its_readers_ask_for():
    for name, process in PROCESSES.items():
        assert process.name == name
        assert process.title and process.at
        assert "any_of" in process.runs_when
