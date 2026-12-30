"""Rules tied to the fields and calculations that they name (gh#3534)."""

from __future__ import annotations

import ast
from pathlib import Path
from types import SimpleNamespace

from edited_sample import sample_with
import pytest

from supy.data_model.core.physics_written import option_name
from supy.data_model.core.rule import Rule, RuleError
from supy.data_model.validation.normalise import normalise_config
from supy.data_model.validation.rule_binding import (
    bind_rules,
    compile_rules,
    place_in_file,
)
from supy.data_model.validation.rules.site_kernels import SMALLEST_ROUGHNESS_LENGTH
from supy.data_model.validation.value_uses import RunValues

pytestmark = [pytest.mark.unit, pytest.mark.cfg, pytest.mark.contract("C-VALID")]

BINDING = "supy.data_model.validation.rule_binding"
PHYSICS = "model.physics"
SITE = "sites.*.properties"
SOURCE = Path(__file__).parents[2] / "src" / "supy"


def _bind(
    condition: str, passes: dict[str, object] | None = None, when: str | None = None
):
    rule = Rule(
        name="made_up",
        condition=condition,
        message="Check it.",
        gives="doubt",
        source="made up",
        passes=[passes or {}],
        fails=[{}],
        when=when,
    )
    (bound,) = bind_rules([rule])
    return bound


def _named(address: str, value: object) -> object:
    """Return *value*, for a method the name of the option chosen."""
    option = address.removeprefix(f"{PHYSICS}.")
    return value if option == address else option_name(option, value)


def test_the_rules_of_the_package_name_what_the_graph_has():
    named = {
        bound.rule.name: (
            bound.rule.condition,
            bound.rule.gives,
            *bound.reads.values(),
            *([bound.rule.when, *bound.applies.values()] if bound.applies else []),
        )
        for bound in compile_rules()
    }
    z = f"{SITE}.z"
    assert named == {
        "forcing_height_above_given_roughness": (
            "z >= forcing_height_limit",
            "cannot run",
            z,
            f"{SITE}@forcing_height_limit",
        ),
        "forcing_height_above_computed_roughness": (
            "z >= computed_forcing_height",
            "cannot run",
            z,
            f"{SITE}@computed_forcing_height",
        ),
        "forcing_height_above_canopy": (
            "z > canopy_height",
            "cannot run",
            z,
            f"{SITE}@canopy_height",
        ),
        "forcing_height_above_mean_building": (
            "z > land_cover.bldgs.height",
            "cannot run",
            z,
            f"{SITE}.land_cover.bldgs@height",
        ),
        "forcing_height_low_for_mean_building": (
            "z >= usual_height.above_mean.lowest",
            "doubt",
            z,
            f"{SITE}@usual_height.above_mean.lowest",
        ),
        "forcing_height_low_for_tallest_building": (
            "z >= usual_height.above_tallest.lowest",
            "doubt",
            z,
            f"{SITE}@usual_height.above_tallest.lowest",
        ),
        "forcing_height_high_for_mean_building": (
            "z <= usual_height.above_mean.highest",
            "doubt",
            z,
            f"{SITE}@usual_height.above_mean.highest",
        ),
        "roughness_length_below_displacement": (
            "z0m_in < zdm_in",
            "doubt",
            f"{SITE}.z0m_in",
            f"{SITE}.zdm_in",
        ),
        "computed_roughness_not_zero": (
            "smallest_roughness_length >= 1e-300",
            "cannot run",
            f"{SITE}@smallest_roughness_length",
        ),
        "land_cover_sum": (
            "land_cover.area_total == 1",
            "cannot run",
            f"{SITE}.land_cover@area_total",
        ),
        "hf08_needs_canopy": (
            "land_cover.canopy_plan_area > 0",
            "cannot run",
            f"{SITE}.land_cover@canopy_plan_area",
            "roughness_sublayer is HF08",
            f"{PHYSICS}.roughness_sublayer",
        ),
        "vg00_suits_buildings": (
            "land_cover.bldgs.sfr > 0",
            "doubt",
            f"{SITE}.land_cover.bldgs.sfr",
            "roughness_length_heat is VG00",
            f"{PHYSICS}.roughness_length_heat",
        ),
        "spartacus_needs_facet_storage_heat": (
            "storage_heat is one of ehc, stebbs",
            "cannot run",
            f"{PHYSICS}.storage_heat",
            "net_radiation is spartacus and land_cover.bldgs.sfr > 0",
            f"{PHYSICS}.net_radiation",
            f"{SITE}.land_cover.bldgs.sfr",
        ),
        "layer_heights_rise": (
            "vertical_layers.height[i + 1] > vertical_layers.height[i]",
            "cannot run",
            f"{SITE}.vertical_layers.height",
            f"{SITE}.vertical_layers.height",
            "net_radiation is spartacus",
            f"{PHYSICS}.net_radiation",
        ),
        "layer_not_overfull": (
            "vertical_layers.building_frac[i] + vertical_layers.veg_frac[i] <= 1.000001",
            "cannot run",
            f"{SITE}.vertical_layers.building_frac",
            f"{SITE}.vertical_layers.veg_frac",
            "net_radiation is spartacus",
            f"{PHYSICS}.net_radiation",
        ),
    }


def test_the_smallest_roughness_length_is_that_of_the_present_check():
    (rule,) = (
        b.rule for b in compile_rules() if b.rule.name == "computed_roughness_not_zero"
    )
    name = "smallest_roughness_length"
    assert rule.requires.holds({name: SMALLEST_ROUGHNESS_LENGTH})
    assert not rule.requires.holds({name: SMALLEST_ROUGHNESS_LENGTH * 0.99})


@pytest.mark.parametrize("bound", compile_rules(), ids=lambda bound: bound.rule.name)
def test_every_example_gives_what_it_states(bound):
    for expected, examples in ((True, bound.rule.passes), (False, bound.rule.fails)):
        for example in examples:
            edits = {place_in_file(name): value for name, value in example.items()}
            run = RunValues(normalise_config(sample_with(edits)).data)
            values = {
                name: _named(place, run.outcome(place).value)
                for name, address in {**bound.reads, **bound.applies}.items()
                for place in [address.replace(".*", "[0]")]
            }
            assert all(part.holds(values) for part in bound.rule.applies)
            met = [bound.rule.requires.holds(v) for v in bound.rule.cases(values)]
            assert met
            assert all(met) is expected


@pytest.mark.parametrize(
    ("condition", "address"),
    [
        ("land_cover.bldgs.bldgh < 1000", f"{SITE}.land_cover.bldgs.bldgh"),
        ("land_cover.bldgs.height < 1000", f"{SITE}.land_cover.bldgs@height"),
        # Neither has a unit, and none is needed beside a number.
        (
            "land_cover.bldgs.frontal_area < 9",
            f"{SITE}.land_cover.bldgs@frontal_area",
        ),
        ("lumps.veg_type < 3", f"{SITE}.lumps.veg_type"),
        ("canopy_height < z", f"{SITE}@canopy_height"),
        ("land_cover.bldgs.sfr < land_cover.paved.sfr", f"{SITE}.land_cover.bldgs.sfr"),
        ("vertical_layers.height[i] >= 0", f"{SITE}.vertical_layers.height"),
        ("vertical_layers.height[i] < z", f"{SITE}.vertical_layers.height"),
    ],
)
def test_a_name_is_a_field_or_a_result(condition, address):
    assert next(iter(_bind(condition).reads.values())) == address


@pytest.mark.parametrize(
    ("condition", "said"),
    [
        ("z > canopy_hight", "there is no value 'canopy_hight'"),
        ("roughness_length_momentum > 1", "'roughness_length_momentum' is a method"),
        ("snow > 1", "'snow' is a method"),
        ("land_cover.bldgs > 1", "'land_cover.bldgs' is not one number"),
        (
            "vertical_layers.height > 1",
            "'vertical_layers.height' is not one number; an entry of it is "
            "vertical_layers.height[i]",
        ),
        ("vertical_layers.hight[i] > 1", "there is no list 'vertical_layers.hight'"),
        ("z[i] > 1", "'z' is no list with a number for each layer"),
        ("canopy_height[i] > 1", "there is no list 'canopy_height'"),
        ("vertical_layers.roofs[i] > 1", "'vertical_layers.roofs' is no list with"),
        # Left out, it has an entry for each layer, whatever its default is.
        ("vertical_layers.veg_ext[i] > 1", "'vertical_layers.veg_ext' is no list with"),
        ("z + land_cover.bldgs.sfr > 1", "it compares different units: m and 1"),
        (
            "vertical_layers.height[i] > vertical_layers.veg_frac[i]",
            "it compares different units: m and 1",
        ),
        ("z > land_cover.bldgs.sfr", "it compares different units: m and 1"),
        (
            "z > land_cover.bldgs.frontal_area",
            "'land_cover.bldgs.frontal_area' declares no unit",
        ),
    ],
)
def test_what_cannot_be_compared_is_refused_by_name(condition, said):
    with pytest.raises(RuleError) as refused:
        _bind(condition)
    assert str(refused.value).startswith("rule 'made_up': ")
    assert said in str(refused.value)


def test_a_choice_is_of_a_method_by_its_name_in_a_file():
    bound = _bind("snow is enabled", when="net_radiation is one of narp, spartacus")
    assert bound.reads == {"snow": f"{PHYSICS}.snow_use"}
    assert bound.applies == {"net_radiation": f"{PHYSICS}.net_radiation"}


@pytest.mark.parametrize(
    ("condition", "said"),
    [
        ("z is ohm", "'z' is not one of the methods in model.physics"),
        ("snow_use is enabled", "'snow_use' is not one of the methods"),
        ("stebbs is default", "'stebbs' has no options to choose from"),
        (
            "storage_heat is ohmm",
            "'storage_heat' has no option 'ohmm', only observed, ohm, ",
        ),
        ("stebbs.capacitance is default", "has no options to choose from"),
        # An option that the model does not have any more.
        ("storage_heat is estm", "'storage_heat' has no option 'estm'"),
        ("net_radiation is narp_air", "has no option 'narp_air', only observed, narp"),
        # An option with nothing but settings has no name of its own.
        (
            "emissions is heat",
            "'emissions' has no option 'heat', only observed, stebbs",
        ),
    ],
)
def test_a_choice_that_does_not_exist_is_refused_by_name(condition, said):
    for texts in ({"condition": condition}, {"condition": "z > 1", "when": condition}):
        with pytest.raises(RuleError) as refused:
            _bind(**texts)
        assert str(refused.value).startswith("rule 'made_up': ")
        assert said in str(refused.value)


def test_a_code_without_a_name_is_called_by_its_number():
    assert option_name("stability", 0) == "0"


def test_where_a_rule_applies_is_held_to_the_same():
    with pytest.raises(RuleError, match="different units: m and 1"):
        _bind("z > 1", when="storage_heat is ohm and z > land_cover.bldgs.sfr")


def test_a_name_with_two_meanings_is_refused(monkeypatch):
    block = f"{SITE}.land_cover"
    two = {f"{block}@bldgs.height": None, f"{block}.bldgs@height": None}
    graph = SimpleNamespace(uses=two, nodes={})
    monkeypatch.setattr(f"{BINDING}.compile_activation_graph", lambda: graph)
    with pytest.raises(RuleError, match=r"'land_cover\.bldgs\.height' stands for"):
        _bind("land_cover.bldgs.height > 1")


@pytest.mark.parametrize(
    ("name", "said"),
    [
        ("land_cover.bldg.sfr", "there is no value"),
        ("canopy_height", "which is calculated"),
        ("snow_use", "there is no value 'snow_use'"),
    ],
)
def test_an_example_gives_what_a_file_has(name, said):
    with pytest.raises(RuleError, match=f"^rule 'made_up': .*{said}"):
        _bind("z > 1", passes={name: 1})


def test_an_example_is_placed_as_in_the_file():
    assert place_in_file("land_cover.bldgs.sfr") == (
        "sites[0].properties.land_cover.bldgs.sfr"
    )
    assert place_in_file("snow") == "model.physics.snow"
    assert place_in_file("vertical_layers.height") == (
        "sites[0].properties.vertical_layers.height"
    )


def test_nothing_else_in_the_package_imports_the_rules():
    own = {"rule", "rule_file", "rule_binding", "rule_check"}
    users = set()
    for path in SOURCE.rglob("*.py"):
        for node in ast.walk(ast.parse(path.read_text(encoding="utf-8"))):
            if isinstance(node, ast.ImportFrom | ast.Import):
                names = {alias.name for alias in node.names}
                modules = {*names, getattr(node, "module", None) or ""}
                if own & {module.rpartition(".")[2] for module in modules}:
                    users.add(path.stem)
    # The hidden option of ``suews validate`` that compares them with its report, and
    # the setting that lets them decide, which imports them only where it is chosen.
    assert users <= own | {"check_differences", "deciding_rules"}


def test_the_build_installs_every_rule_file():
    listed = (SOURCE / "meson.build").read_text(encoding="utf-8")
    files = list((SOURCE / "data_model" / "rules").iterdir())
    data = [path.name for path in files if path.suffix in {".py", ".yml"}]
    assert "roughness.yml" in data
    assert [n for n in data if f"'data_model/rules/{n}'" not in listed] == []
