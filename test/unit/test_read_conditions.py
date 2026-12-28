"""Test the compiled ``read_when`` activation graph and schema source witnesses.

The ``read_when`` declarations on the data-model classes are compiled into the
activation graph by ``validation/read_conditions.py``. Both the pre-check
(gh#2686) and the validation engine's live-model shape walker (gh#2687) now
read this graph directly; the transitional engine-parity spies from gh#2672
were removed with the engine's own predicates in gh#2687.

This module tests:

- the compiler's validation rules (inheritance, cycle refusal, unknown switches
  and values, per-child overrides, exported JSON Schema coverage);
- the source-truth witnesses from gh#2689 and gh#2706, checking that the
  compiled graph gives the answer the Fortran/Rust model source gives across
  admissible configurations.
"""

from copy import deepcopy
import math

from pydantic import BaseModel, ConfigDict, Field
import pytest

from supy._env import trv_supy_module
from supy.data_model.core._yaml_io import safe_load_yaml
from supy.data_model.core.config import SUEWSConfig
from supy.data_model.core.model import StorageHeatMethod
from supy.data_model.core.physics_families import (
    canonical_physics_name,
    flatten_physics_in_config,
)
from supy.data_model.core.read_when import (
    NON_WATER_SURFACES,
    always,
    describe_read_when,
    f32,
    gt,
    is_in,
    never,
    not_in,
    read_when,
)
from supy.data_model.validation.engine import validate_config
import supy.data_model.validation.read_conditions as rc
from supy.data_model.validation.read_conditions import (
    ReadConditionError,
    compile_activation_graph,
)
from supy.data_model.core.physics_written import respell_options

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID"),
]

# Test data, read only when soil_moisture is observed: a whole-store
# observation layer and a field capacity with capacity * depth >= the
# store capacity on every sample surface.
_OBSERVED_SOIL_FIELD_CAPACITY = 0.6
_MM_PER_M = 1000.0
_HALF_ULP_AT_RSL_BOUND = 2.0**-57


def _baseline() -> dict:
    sample = trv_supy_module / "sample_data" / "sample_config.yml"
    mapping = safe_load_yaml(sample.read_text(encoding="utf-8"))
    flatten_physics_in_config(mapping)
    for site in mapping["sites"]:
        properties = site["properties"]
        land_cover = properties["land_cover"]
        depth = land_cover["paved"]["soil_depth"]
        depth_mm = depth["value"] if isinstance(depth, dict) else depth
        properties["soil_observation"] = {"layer_depth": depth_mm / _MM_PER_M}
        for surface in NON_WATER_SURFACES:
            land_cover[surface]["soil_field_capacity"] = _OBSERVED_SOIL_FIELD_CAPACITY
    return mapping


def _set(mapping: dict, path: str, value) -> None:
    """Write *value* at *path* (``*`` = every site) the way the mapping holds it."""
    segments = path.split(".")
    targets = [mapping]
    for seg in segments[:-1]:
        nxt = []
        for target in targets:
            if seg == "*":
                nxt.extend(target)
            elif isinstance(target, list):
                nxt.append(target[int(seg)])
            else:
                nxt.append(target.setdefault(seg, {}))
        targets = nxt
    leaf = segments[-1]
    for target in targets:
        current = target.get(leaf)
        if isinstance(current, dict):
            current["value"] = value
        elif isinstance(value, bool) or isinstance(current, (int, float)):
            target[leaf] = value  # booleans and plain numbers (day flags) stay plain
        else:
            target[leaf] = {"value": value}


def _sfr(surface: str, site: str = "*") -> str:
    return f"sites.{site}.properties.land_cover.{surface}.sfr"


# --- the compiler --------------------------------------------------------


def test_graph_sources_and_gates_are_derived_from_the_schema():
    """The compiled sources are the switches the declarations name."""
    graph = compile_activation_graph()
    assert "model.physics.storage_heat" in graph.sources
    assert "model.physics.stebbs.enabled" in graph.sources
    assert "sites.*.properties.snow" in graph.edges["model.physics.snow_use"]
    # The retired input is absent, rather than a declared unread field (gh#2651).
    assert "sites.*.properties.narp_trans_site" not in graph.nodes


def test_a_declaration_is_inherited_by_what_its_block_holds():
    graph = compile_activation_graph()
    block = graph.condition("sites.*.properties.snow")
    inner = graph.condition("sites.*.properties.snow.tau_cold_snow")
    assert block and inner == block


def _compile(root: type[BaseModel]) -> rc.ActivationGraph:
    return compile_activation_graph.__wrapped__(root)


def test_graph_sources_and_edges_include_all_three_conditions():
    class Root(BaseModel):
        read_switch: bool
        required_switch: bool
        authored_switch: bool
        x: float = Field(
            json_schema_extra={
                "read_when": read_when(is_in("read_switch", True)),
                "required_when": read_when(is_in("required_switch", True)),
                "authored_when": read_when(is_in("authored_switch", True)),
            }
        )

    graph = _compile(Root)
    assert graph.sources == {"read_switch", "required_switch", "authored_switch"}
    assert graph.edges == {
        "read_switch": {"x"},
        "required_switch": {"x"},
        "authored_switch": {"x"},
    }


def test_unknown_switch_is_refused_naming_the_field():
    class Root(BaseModel):
        x: float = Field(
            default=0.0,
            json_schema_extra={"read_when": read_when(is_in("model.nope", True))},
        )

    with pytest.raises(ReadConditionError, match=r"Root\.x: .*'model\.nope'"):
        _compile(Root)


def test_unknown_value_is_refused_naming_the_field():
    class Physics(BaseModel):
        storage_heat: int = 1

    class Model(BaseModel):
        physics: Physics = Physics()

    class Root(BaseModel):
        model: Model = Model()
        x: float = Field(
            default=0.0,
            json_schema_extra={
                "read_when": read_when(is_in("model.physics.storage_heat", "ehc"))
            },
        )

    # storage_heat is an int here, not a switch with names: refused as such.
    with pytest.raises(ReadConditionError, match=r"Root\.x"):
        _compile(Root)

    class Physics2(BaseModel):
        storage_heat: StorageHeatMethod = StorageHeatMethod.EHC

    class Model2(BaseModel):
        physics: Physics2 = Physics2()

    class Root2(BaseModel):
        model: Model2 = Model2()
        x: float = Field(
            default=0.0,
            json_schema_extra={
                "read_when": read_when(is_in("model.physics.storage_heat", "no_such"))
            },
        )

    with pytest.raises(ReadConditionError, match=r"Root2\.x: .*no_such"):
        _compile(Root2)


def test_cycle_among_gates_is_refused_naming_a_field():
    class Root(BaseModel):
        a: bool = Field(
            default=True, json_schema_extra={"read_when": read_when(is_in("b", True))}
        )
        b: bool = Field(
            default=True, json_schema_extra={"read_when": read_when(is_in("a", True))}
        )

    with pytest.raises(
        ReadConditionError, match=r"Root\.[ab]: read conditions form a cycle"
    ):
        _compile(Root)


@pytest.mark.parametrize(
    "first, second",
    [
        ("read_when", "required_when"),
        ("read_when", "authored_when"),
        ("required_when", "authored_when"),
    ],
)
def test_cycle_across_condition_kinds_is_refused(first, second):
    declared = {first: read_when(is_in("b", True))}
    if first == "read_when":
        # Keep the read dependency out of the presence condition.
        declared["required_when"] = never()

    class Root(BaseModel):
        a: bool = Field(json_schema_extra=declared)
        b: bool = Field(json_schema_extra={second: read_when(is_in("a", True))})

    with pytest.raises(
        ReadConditionError, match=r"Root\.[ab]: read conditions form a cycle"
    ):
        _compile(Root)


@pytest.mark.parametrize("key", ["read_when", "required_when", "authored_when"])
def test_foreign_wildcard_is_refused_for_each_condition(key):
    declared = {key: read_when(is_in("switches.*.on", True))}
    if key == "read_when":
        declared["required_when"] = never()

    class Switch(BaseModel):
        on: bool

    class Tile(BaseModel):
        x: float = Field(json_schema_extra=declared)

    class Root(BaseModel):
        switches: list[Switch]
        tiles: list[Tile]

    with pytest.raises(
        ReadConditionError,
        match=r"Tile\.x: 'switches\.\*\.on' has a list index the field does not share",
    ):
        _compile(Root)


@pytest.mark.parametrize(
    "key, answer", [("read_when", "is_read"), ("required_when", "is_required")]
)
def test_class_default_is_replaced_by_a_field_declaration(key, answer):
    class Block(BaseModel):
        model_config = ConfigDict(json_schema_extra={key: read_when(is_in("on", True))})
        gated: float = 0.0
        free: float = Field(default=0.0, json_schema_extra={key: {"any_of": [[]]}})

    class Root(BaseModel):
        on: bool = False
        block: Block = Block()

    ask = getattr(_compile(Root), answer)
    assert ask(Root(on=False), "block.gated") is False
    assert ask(Root(on=True), "block.gated") is True
    assert ask(Root(on=False), "block.free") is True


def test_unreadable_switch_gives_no_answer():
    class Root(BaseModel):
        on: bool | None = None
        x: float = Field(
            default=0.0, json_schema_extra={"read_when": read_when(is_in("on", True))}
        )

    assert _compile(Root).is_read(Root(), "x") is None


def test_a_condition_that_contradicts_itself_waits_for_no_switch():
    declared = {
        "read_when": read_when(is_in("on", True)),
        "required_when": read_when(is_in("on", False)),
    }

    class Root(BaseModel):
        on: bool | None = None
        x: float = Field(default=0.0, json_schema_extra=declared)

    graph = _compile(Root)
    assert graph.is_read(Root(), "x") is None
    assert graph.is_required(Root(), "x") is False
    assert graph.ways("x") == ()


def _left_open(graph, config, path, *wrong, **kwargs):
    """Say which of the *wrong* values leave open whether *path* is needed."""
    return set(
        graph.left_open_by(config, path, lambda source: {source} & set(wrong), **kwargs)
    )


def test_a_wrong_value_leaves_open_only_what_the_others_do_not_settle():
    class Tile(BaseModel):
        share: float = 0.0
        x: float = Field(
            default=0.0,
            json_schema_extra={
                "read_when": read_when(
                    [is_in("a", True), gt(".share", 0.0)],
                    [is_in("b", True), gt(".share", 0.0)],
                )
            },
        )

    class Root(BaseModel):
        a: bool = False
        b: bool = False
        tiles: list[Tile] = Field(default_factory=list)

    graph, share = _compile(Root), "tiles.0.share"

    def left_open(wrong, *, tiles=(0.5,), path="tiles[0].x", **options):
        config = Root(tiles=[Tile(share=value) for value in tiles], **options)
        return _left_open(graph, config, path, *wrong)

    assert left_open([]) == set()
    # Either option can ask for the value, and so can a wrong share.
    assert left_open(["a"]) == {"a"}
    assert left_open(["a", "b", share]) == {"a", "b", share}
    # A usable option asks for it already, or no usable one can.
    assert left_open(["a"], b=True) == set()
    assert left_open([share]) == set()
    assert left_open([share, "a"], b=True) == {share}
    # Without an area it is not needed, whatever the options say.
    assert left_open(["a", "b"], tiles=(0.0,)) == set()
    # A share decides about its own tile.
    assert left_open([share], b=True, tiles=(0.5, 0.5), path="tiles[1].x") == set()


def test_a_way_of_another_rule_is_left_out_of_what_is_open():
    class Root(BaseModel):
        a: bool = False
        b: float = 0.0
        x: float = Field(
            default=0.0,
            json_schema_extra={"read_when": read_when(is_in("a", True), gt("b", 0.0))},
        )

    graph = _compile(Root)
    assert _left_open(graph, Root(), "x", "a", "b") == {"a", "b"}
    assert _left_open(graph, Root(a=True), "x", "b") == set()
    apart = {"apart_from": ["a"]}
    assert _left_open(graph, Root(a=True), "x", "a", "b", **apart) == {"b"}
    # A value that is absent, not wrong, leaves nothing to wait for.
    assert _left_open(graph, {}, "x", "a") == {"a"}
    assert _left_open(graph, {}, "x") == set()


def test_sum_and_bounds_are_compared_as_declared():
    graph = compile_activation_graph()
    cond = graph.condition("sites.*.properties.n_buildings")
    sums = [a for conj in cond for a in conj if len(a.paths) > 1]
    assert sums and sums[0].op == "gt"
    assert math.isclose(sums[0].operand, 0.1, rel_tol=1e-6)


def test_a_sum_is_added_left_to_right_as_the_engine_adds():
    """At a bound, compensated summation and left-to-right addition differ."""

    class Root(BaseModel):
        a: float = 0.0
        b: float = 0.0
        c: float = 0.0
        x: float = Field(
            default=0.0,
            json_schema_extra={"read_when": read_when(gt(["a", "b", "c"], f32(0.1)))},
        )

    tiny = _HALF_ULP_AT_RSL_BOUND
    root = Root(a=f32(0.1), b=tiny, c=tiny)
    assert (root.a + root.b + root.c > f32(0.1)) is False  # the engine's arithmetic
    assert _compile(Root).is_read(root, "x") is False


def test_a_switch_value_outside_its_domain_gives_no_answer():
    class Physics(BaseModel):
        storage_heat: int | StorageHeatMethod = StorageHeatMethod.EHC
        enabled: bool | int = True

    class Root(BaseModel):
        physics: Physics = Physics()
        x: float = Field(
            default=0.0,
            json_schema_extra={
                "read_when": read_when(not_in("physics.storage_heat", "observed"))
            },
        )
        y: float = Field(
            default=0.0,
            json_schema_extra={"read_when": read_when(is_in("physics.enabled", True))},
        )

    graph = _compile(Root)
    assert graph.is_read(Root(), "x") is True
    assert graph.is_read({"physics": {"storage_heat": 999}}, "x") is None
    assert graph.is_read({"physics": {"enabled": 1}}, "y") is None


def test_a_redefined_field_must_repeat_its_base_declaration():
    """The exported schema has no class hierarchy, so each field carries its own."""

    class Base(BaseModel):
        on: bool = True
        x: float = Field(
            default=0.0, json_schema_extra={"read_when": read_when(is_in("on", True))}
        )

    class Child(Base):
        x: float = Field(default=1.0)

    with pytest.raises(ReadConditionError, match=r"Child\.x: redefines"):
        _compile(Child)


def test_every_redefined_waterdist_carries_its_condition_in_the_exported_schema():
    schema = SUEWSConfig.model_json_schema()
    carriers = {
        name: d["properties"]["waterdist"]
        for name, d in schema["$defs"].items()
        if "waterdist" in d.get("properties", {})
    }
    assert len(carriers) >= 4
    missing = sorted(n for n, prop in carriers.items() if "read_when" not in prop)
    assert not missing, f"waterdist without read_when in the exported schema: {missing}"


def _schema_sites() -> set[tuple[str, str | None, str | None]]:
    """Every read condition the exported JSON Schema carries, by class name."""
    schema = SUEWSConfig.model_json_schema()
    found = set()
    models = {**schema.get("$defs", {}), SUEWSConfig.__name__: schema}
    for name, definition in models.items():
        if rc.READ_WHEN_KEY in definition:
            found.add((name, None, None))
        for fld, prop in definition.get("properties", {}).items():
            if rc.READ_WHEN_KEY in prop:
                found.add((name, fld, None))
            for child in prop.get(rc.READ_WHEN_FIELDS_KEY, {}):
                found.add((name, fld, child))
    return found


def test_the_compiler_reads_every_declaration_the_schema_carries():
    """The sweep's inventory is the compiler's, and equals the exported schema's."""
    inventory = {
        (s.owner.__name__, s.field, s.child) for s in compile_activation_graph().sites
    }
    assert inventory == _schema_sites()


def test_a_redefined_field_must_repeat_its_base_per_child_conditions():
    class Held(BaseModel):
        k: float = 0.0

    class Base(BaseModel):
        layers: Held = Field(
            default_factory=Held,
            json_schema_extra={"read_when_fields": {"k": never()}},
        )

    class Child(Base):
        layers: Held = Field(default_factory=Held)

    class Root(BaseModel):
        child: Child = Field(default_factory=Child)

    with pytest.raises(ReadConditionError, match=r"Child\.layers: .*read_when_fields"):
        _compile(Root)


def test_a_redefined_field_must_repeat_each_inherited_per_child_entry():
    class Held(BaseModel):
        k: float = 0.0
        dz: float = 0.0

    class Base(BaseModel):
        layers: Held = Field(
            default_factory=Held,
            json_schema_extra={"read_when_fields": {"k": never(), "dz": never()}},
        )

    class Child(Base):
        layers: Held = Field(
            default_factory=Held,
            json_schema_extra={"read_when_fields": {"k": always()}},
        )

    class Root(BaseModel):
        child: Child = Field(default_factory=Child)

    with pytest.raises(ReadConditionError, match=r"Child\.layers: .*\['dz'\]"):
        _compile(Root)


_EVETR_ALPHA = "sites.0.properties.land_cover.evetr.alpha_bio_co2"

# A setting that runs STEBBS storage heat: the validator accepts method 7
# only with STEBBS enabled and a SPARTACUS radiation method.
_STEBBS_STORAGE = {
    "model.physics.storage_heat": 7,
    "model.physics.stebbs.enabled": True,
    "model.physics.net_radiation": 1003,
}


def _balanced(**fractions: float) -> dict:
    """Edits setting site 0's *fractions*, with paved taking up the difference.

    The fractions of a site must sum to one; a witness that moved one of them
    alone would describe a configuration the model refuses.
    """
    land_cover = _baseline()["sites"][0]["properties"]["land_cover"]

    def sfr(surface: str) -> float:
        value = land_cover[surface]["sfr"]
        return value["value"] if isinstance(value, dict) else value

    paved = sfr("paved") - sum(v - sfr(s) for s, v in fractions.items())
    assert 0.0 <= paved <= 1.0, f"paved cannot balance {fractions}"
    return {
        **{_sfr(s, "0"): v for s, v in fractions.items()},
        _sfr("paved", "0"): paved,
    }


def _admissible(edits: dict) -> SUEWSConfig:
    """The sample with *edits* applied, as a configuration the model accepts.

    Accepted means the validator's own route (``validate_config``, ``dev``
    mode so that the experimental STEBBS and snow options count, scientific
    fixes off) gives at least ``config_runnable``. A refused setting fails the
    calling test with the validator's reasons; it is never dropped. The checks
    that only the Rust bridge or the kernel make after loading cannot run in a
    test without the built package, so they are not part of this boundary.
    The configuration is returned after ``SUEWSConfig`` has filled in its
    defaults.
    """
    mapping = _baseline()
    for at, value in edits.items():
        _set(mapping, at, value)
    written = deepcopy(mapping)
    respell_options(written)  # the edits give codes; a file gives names (gh#2913)
    report = validate_config(written, mode="dev", science_fixes="off")
    if not report.is_config_runnable:
        reasons = [getattr(e, "message", str(e)) for e in report.errors]
        pytest.fail(f"the model refuses this setting ({report.verdict}): {reasons}")
    return SUEWSConfig(**mapping)


# Expected answers taken from the model source for concrete settings of the
# sample (flattened physics): (path, edits, read). Each row pins what the
# model source actually reads at a configuration the validator accepts
# (``_admissible``) and verifies that the compiled ``read_when`` graph agrees.
# The source side is read from the code, not observed by running the kernel;
# sources are cited in the pull request that added each row.
_SOURCE_WITNESSES = [
    # STEBBS block: deprecated same_* switches never read; capacitance read with STEBBS on.
    (
        "model.physics.stebbs.same_albedo_wall",
        {"model.physics.stebbs.enabled": True},
        False,
    ),
    (
        "model.physics.stebbs.capacitance",
        {"model.physics.stebbs.enabled": True},
        True,
    ),
    (
        "model.physics.stebbs.capacitance",
        {"model.physics.stebbs.enabled": False},
        False,
    ),
    (
        "model.physics.stebbs.same_albedo_wall",
        {"model.physics.stebbs.enabled": True},
        False,
    ),
    # Roof states: SPARTACUS only; tin only under explicit EHC coupling.
    (
        "sites[0].initial_states.roofs[0].tsfc",
        {"model.physics.net_radiation": 3},
        False,
    ),
    (
        "sites[0].initial_states.roofs[0].tsfc",
        {"model.physics.net_radiation": 1003, "model.physics.storage_heat": 5},
        True,
    ),
    (
        "sites[0].initial_states.roofs[0].tin",
        {
            "model.physics.net_radiation": 1003,
            "model.physics.storage_heat": 5,
            "model.physics.ehc_surface_coupling": 0,
        },
        True,
    ),
    (
        "sites[0].initial_states.roofs[0].tin",
        {
            "model.physics.net_radiation": 1003,
            "model.physics.storage_heat": 5,
            "model.physics.ehc_surface_coupling": 1,
        },
        False,
    ),
    # Land-cover tin: the same coupling; with SPARTACUS the roofs and walls stand
    # for the buildings (suews_phys_ehc.f95).
    (
        "sites[0].initial_states.paved.tin",
        {
            "model.physics.net_radiation": 1003,
            "model.physics.storage_heat": 5,
            "model.physics.ehc_surface_coupling": 0,
        },
        True,
    ),
    (
        "sites[0].initial_states.paved.tin",
        {
            "model.physics.net_radiation": 1003,
            "model.physics.storage_heat": 5,
            "model.physics.ehc_surface_coupling": 1,
        },
        False,
    ),
    (
        "sites[0].initial_states.paved.tin",
        {
            "model.physics.net_radiation": 3,
            "model.physics.storage_heat": 5,
            "model.physics.ehc_surface_coupling": 1,
        },
        False,
    ),
    (
        "sites[0].initial_states.bldgs.tin",
        {
            "model.physics.net_radiation": 3,
            "model.physics.storage_heat": 5,
            "model.physics.ehc_surface_coupling": 0,
        },
        True,
    ),
    (
        "sites[0].initial_states.bldgs.tin",
        {
            "model.physics.net_radiation": 1003,
            "model.physics.storage_heat": 5,
            "model.physics.ehc_surface_coupling": 0,
        },
        False,
    ),
    # Enhanced biogenic pair: read on evergreen trees, and on the first
    # present vegetated surface when evergreen trees are absent.
    (
        "sites[0].properties.land_cover.evetr.alpha_enh_bioco2",
        {"model.physics.emissions": 31},
        True,
    ),
    (
        "sites[0].properties.land_cover.dectr.alpha_enh_bioco2",
        {
            "model.physics.emissions": 31,
            _sfr("evetr", "0"): 0.0,
            _sfr("dectr", "0"): 0.02,
            _EVETR_ALPHA: -999.0,  # sentinel: the kernel takes its fallback
        },
        True,
    ),
    (
        "sites[0].properties.land_cover.dectr.alpha_enh_bioco2",
        {"model.physics.emissions": 31, **_balanced(evetr=0.1)},
        False,
    ),
    (
        "sites[0].properties.land_cover.grass.beta_enh_bioco2",
        {
            "model.physics.emissions": 31,
            **_balanced(evetr=0.0, dectr=0.0),
            _EVETR_ALPHA: -999.0,  # sentinel: the kernel takes its fallback
        },
        True,
    ),
    (
        "sites[0].properties.land_cover.grass.beta_enh_bioco2",
        {
            "model.physics.emissions": 31,
            _sfr("evetr", "0"): 0.0,
            _sfr("dectr", "0"): 0.02,
        },
        False,
    ),
    # The other biogenic fields: by emissions family and fractions.
    (
        "sites[0].properties.land_cover.grass.beta_bio_co2",
        {"model.physics.emissions": 41},
        True,
    ),
    # The general family averages the plants with an area: the site has no
    # evergreen trees here, whose enhanced pair it still reads.
    (
        "sites[0].properties.land_cover.evetr.alpha_bio_co2",
        {
            "model.physics.emissions": 31,
            **_balanced(evetr=0.0),
        },
        False,
    ),
    (
        "sites[0].properties.land_cover.evetr.alpha_enh_bioco2",
        {
            "model.physics.emissions": 31,
            **_balanced(evetr=0.0),
        },
        True,
    ),
    (
        "sites[0].properties.land_cover.grass.resp_a",
        {"model.physics.emissions": 11},
        True,
    ),
    (
        "sites[0].properties.land_cover.grass.resp_a",
        {"model.physics.emissions": 2},
        False,
    ),
    # OHM: the wet/dry threshold never on paved; read on grass with a soil store.
    (
        "sites[0].properties.land_cover.paved.ohm_threshold_wet_dry",
        {"model.physics.storage_heat": 1},
        False,
    ),
    (
        "sites[0].properties.land_cover.grass.ohm_threshold_wet_dry",
        {"model.physics.storage_heat": 1},
        True,
    ),
    # DyOHM reads the static coefficients until a full day of means (gh#2810).
    (
        "sites[0].properties.land_cover.grass.ohm_coef",
        {"model.physics.storage_heat": 6},
        True,
    ),
    # Snow and observed soil moisture.
    (
        "sites[0].properties.land_cover.grass.snowpack_limit",
        {"model.physics.snow_use": 0},
        False,
    ),
    (
        "sites[0].properties.land_cover.grass.snowpack_limit",
        {"model.physics.snow_use": 1},
        True,
    ),
    (
        "sites[0].properties.land_cover.water.soil_field_capacity",
        {"model.physics.soil_moisture": 1},
        False,
    ),
    (
        "sites[0].properties.land_cover.grass.soil_field_capacity",
        {"model.physics.soil_moisture": 1},
        True,
    ),
    # Material layers: dz only under EHC, DyOHM and the surface's own scheme
    # (STEBBS off the buildings, DyOHM-building on them).
    (
        "sites[0].properties.land_cover.paved.thermal_layers.dz",
        {"model.physics.storage_heat": 1},
        False,
    ),
    (
        "sites[0].properties.land_cover.paved.thermal_layers.dz",
        {"model.physics.storage_heat": 5},
        True,
    ),
    (
        "sites[0].properties.land_cover.paved.thermal_layers.dz",
        _STEBBS_STORAGE,
        True,
    ),
    (
        "sites[0].properties.land_cover.bldgs.thermal_layers.dz",
        _STEBBS_STORAGE,
        False,
    ),
    (
        "sites[0].properties.land_cover.bldgs.thermal_layers.dz",
        {"model.physics.storage_heat": 8},
        True,
    ),
    (
        "sites[0].properties.land_cover.paved.thermal_layers.dz",
        {"model.physics.storage_heat": 8},
        False,
    ),
    (
        "sites[0].properties.land_cover.paved.thermal_layers.rho_cp",
        {"model.physics.storage_heat": 1},
        True,
    ),
    (
        "sites[0].properties.land_cover.bldgs.thermal_layers.rho_cp",
        {"model.physics.storage_heat": 8},
        True,
    ),
    # Material layers: k read outside the storage schemes too (the
    # diagnostic DyOHM surface temperature).
    (
        "sites[0].properties.land_cover.paved.thermal_layers.k",
        {"model.physics.storage_heat": 1},
        True,
    ),
    (
        "sites[0].properties.land_cover.paved.thermal_layers.k",
        {"model.physics.storage_heat": 5},
        True,
    ),
    (
        "sites[0].properties.land_cover.paved.thermal_layers.k",
        {"model.physics.storage_heat": 8},
        False,
    ),
    (
        "sites[0].properties.land_cover.bldgs.thermal_layers.k",
        _STEBBS_STORAGE,
        False,
    ),
    # k and rho_cp on and off the buildings under the two layer schemes
    # that skip one of them (STEBBS skips the buildings, DyOHM-building
    # skips the rest).
    (
        "sites[0].properties.land_cover.paved.thermal_layers.k",
        _STEBBS_STORAGE,
        True,
    ),
    (
        "sites[0].properties.land_cover.bldgs.thermal_layers.k",
        {"model.physics.storage_heat": 8},
        True,
    ),
    (
        "sites[0].properties.land_cover.paved.thermal_layers.rho_cp",
        _STEBBS_STORAGE,
        True,
    ),
    (
        "sites[0].properties.land_cover.bldgs.thermal_layers.rho_cp",
        _STEBBS_STORAGE,
        False,
    ),
    (
        "sites[0].properties.land_cover.paved.thermal_layers.rho_cp",
        {"model.physics.storage_heat": 8},
        False,
    ),
    # The block itself: unread where the scheme reads none of its layers
    # (STEBBS on the buildings, DyOHM-building on the other surfaces), read
    # under the other of the two. Under storage heat 7 the kernel skips the
    # buildings in the diagnostic DyOHM surface temperature
    # (suews_ctrl_driver.f95:1424) and computes building DyOHM coefficients
    # only for 6 and 8 (suews_phys_ohm.f95:197-206); under 8 the diagnostic
    # update returns at once (suews_ctrl_driver.f95:1418) and the
    # non-building coefficients are skipped (suews_phys_ohm.f95:207-242).
    (
        "sites[0].properties.land_cover.bldgs.thermal_layers",
        _STEBBS_STORAGE,
        False,
    ),
    (
        "sites[0].properties.land_cover.paved.thermal_layers",
        _STEBBS_STORAGE,
        True,
    ),
    (
        "sites[0].properties.land_cover.paved.thermal_layers",
        {"model.physics.storage_heat": 8},
        False,
    ),
    (
        "sites[0].properties.land_cover.bldgs.thermal_layers",
        {"model.physics.storage_heat": 8},
        True,
    ),
]


@pytest.mark.parametrize(("path", "edits", "read"), _SOURCE_WITNESSES)
def test_declarations_give_the_answer_the_source_gives(path, edits, read):
    config = _admissible(edits)
    graph = compile_activation_graph()
    assert graph.is_read(config, path) is read


# Declared over-inclusions: settings the model accepts where the declaration
# says read but the model source does not read the field, because the source
# decides on a value the condition vocabulary (switches and site data) cannot
# name. Over-including a read is the safe direction (see
# ``core/read_when.py``). Each row is (path, edits, premise, why): the premise
# is the source line that decides, cited from reading the code, not observed
# by running the kernel (no kernel runs in this test). The test checks that the
# setting is admissible and that the declaration still says read there; it
# cannot check the premise, which a change to the cited source would void.
# A narrowed declaration fails the test and moves the row to
# ``_SOURCE_WITNESSES``.
_DECLARED_OVER_INCLUSIONS = [
    (
        "sites[0].properties.land_cover.dectr.alpha_enh_bioco2",
        {
            "model.physics.emissions": 31,
            _sfr("evetr", "0"): 0.0,
            _sfr("dectr", "0"): 0.02,
        },
        "src/suews/src/suews_phys_biogenco2.f95:171-186",
        "every vegetated surface's coefficients are valid numbers (not the "
        "-999 sentinel, not NaN), so the kernel takes the all-present branch "
        "with the evergreen pair and never reaches its first-present fallback "
        "(suews_phys_biogenco2.f95:239-262) that would use this pair",
    ),
    (
        "sites[0].properties.land_cover.grass.beta_enh_bioco2",
        {"model.physics.emissions": 31, **_balanced(evetr=0.0, dectr=0.0)},
        "src/suews/src/suews_phys_biogenco2.f95:171-186",
        "as above, for grass when evergreen and deciduous trees are absent",
    ),
    (
        "sites[0].initial_states.roofs[0].tin",
        {
            "model.physics.net_radiation": 1003,
            "model.physics.storage_heat": 5,
            "model.physics.ehc_surface_coupling": 0,
            # Only the first layer is the sentinel: the kernel tests that
            # one alone, so deeper finite layers do not matter.
            "sites.0.properties.vertical_layers.roofs.0.thermal_layers.dz": [
                -999.0,
                0.1,
                0.1,
                0.01,
                0.01,
            ],
        },
        "src/suews/src/suews_phys_ehc.f95:1057",
        "the roof column's first layer thickness is the -999 sentinel, so "
        "explicit EHC skips the conduction that uses tin as its inner "
        "boundary",
    ),
    (
        "sites[0].initial_states.bsoil.tin",
        {
            "model.physics.net_radiation": 3,
            "model.physics.storage_heat": 5,
            "model.physics.ehc_surface_coupling": 0,
            **_balanced(bsoil=0.0),
        },
        "src/suews/src/suews_phys_ehc.f95:933",
        "the ground column weights each surface by its area, here zero",
    ),
    (
        "sites[0].properties.building_archetype.area_footprint",
        {"model.physics.storage_heat": 5},
        "src/supy/data_model/validation/rules/envelope_kernels.py",
        "both areas weight the wall of the envelope in the slab of the building; "
        "this site gives no envelope, which the condition does not look at",
    ),
]


@pytest.mark.parametrize(("path", "edits", "premise", "why"), _DECLARED_OVER_INCLUSIONS)
def test_declared_over_inclusions_still_say_read(path, edits, premise, why):
    config = _admissible(edits)
    graph = compile_activation_graph()
    assert graph.is_read(config, path) is True, f"{why} ({premise})"


def test_a_setting_the_model_refuses_fails_with_its_reason():
    """A witness or over-inclusion row must describe a configuration the model accepts.

    STEBBS storage heat without STEBBS enabled, and fractions that do not sum
    to one, are refused by the validator; the row fails, naming why.
    """
    with pytest.raises(pytest.fail.Exception, match="requires STEBBS to be enabled"):
        _admissible({"model.physics.storage_heat": 7})
    with pytest.raises(pytest.fail.Exception, match="Surface fractions sum to"):
        _admissible({_sfr("evetr", "0"): 0.1})


def test_documented_bounds_are_the_numbers_compared():
    """Printed thresholds are exact: whole numbers in full, others round-trip."""
    assert describe_read_when(read_when(gt("a", 1234567.0))) == "a > 1234567"
    assert describe_read_when(read_when(gt("a", 0.0))) == "a > 0"
    assert describe_read_when(read_when(gt("a", f32(0.005)))) == (
        f"a > {float(f32(0.005))!r}"
    )


def test_documented_options_have_the_names_a_file_gives():
    """An option is named by its written form, a group by what they share."""
    biogenic = is_in(
        "model.physics.emissions",
        *(canonical_physics_name("emissions", code) for code in range(11, 17)),
    )
    spartacus = is_in(
        "model.physics.net_radiation",
        *(canonical_physics_name("net_radiation", code) for code in (1001, 1002, 1003)),
    )
    ehc = not_in("model.physics.storage_heat", "ehc", "dyohm")
    texts = [describe_read_when(read_when(atom)) for atom in (biogenic, spartacus, ehc)]
    assert texts == [
        "emissions.co2.biogenic is rectangular",
        "net_radiation is spartacus",
        "storage_heat is not ehc or dyohm",
    ]


def test_a_malformed_number_gives_no_answer():
    class Root(BaseModel):
        a: float = 0.0
        x: float = Field(
            default=0.0, json_schema_extra={"read_when": read_when(gt("a", 0.0))}
        )

    graph = _compile(Root)
    assert graph.is_read({"a": 1.0}, "x") is True
    assert graph.is_read({"a": True}, "x") is None
    assert graph.is_read({"a": float("nan")}, "x") is None
    assert graph.is_read({"a": 10**400}, "x") is None  # too large for a float


@pytest.mark.parametrize("operand", ["a", None, ("a",)])
def test_a_malformed_sum_is_refused_naming_the_field(operand):
    class Root(BaseModel):
        a: float = 0.0
        x: float = Field(
            default=0.0,
            json_schema_extra={
                "read_when": {"any_of": [[{"sum": operand, "gt": 0.0}]]}
            },
        )

    with pytest.raises(ReadConditionError, match=r"Root\.x: read_when 'sum'"):
        _compile(Root)


def test_a_mapping_is_read_in_the_shape_the_model_is_built_from():
    """Flattened physics answers as the model does; a condition on a nested switch gives no answer."""
    flat = _baseline()  # the sample with its physics block flattened
    nested = safe_load_yaml(
        (trv_supy_module / "sample_data" / "sample_config.yml").read_text(
            encoding="utf-8"
        )
    )
    config = SUEWSConfig(**deepcopy(flat))
    graph = compile_activation_graph()
    path = "sites[0].properties.land_cover.paved.ohm_coef"
    assert graph.is_read(flat, path) is graph.is_read(config, path) is True
    assert graph.is_read(nested, path) is None


def test_a_sibling_path_resolves_at_the_root():
    class Root(BaseModel):
        on: bool = True
        x: float = Field(
            default=0.0, json_schema_extra={"read_when": read_when(is_in(".on", True))}
        )

    assert _compile(Root).is_read(Root(on=False), "x") is False
