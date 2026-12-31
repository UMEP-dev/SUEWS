"""The rulebook page that lists every configuration field and its checks."""

from __future__ import annotations

from collections import Counter
from collections.abc import Mapping
from contextlib import suppress
from copy import deepcopy
from dataclasses import replace
from enum import Enum
import importlib.util
from itertools import product
from pathlib import Path
import re
import sys
from typing import Annotated

from pydantic import BaseModel, Field
import pytest
from validator_field_reads import configurations, schema_fields
import yaml

from supy.data_model.core.config import SUEWSConfig
from supy.data_model.core.field_errors import RuleFinding, StructuredRuleError
from supy.data_model.core.resolution import (
    ParameterRelation,
    RelationOutcome,
    RelationRegistry,
    get_default_registry,
)
from supy.data_model.core.type import FlexibleRefValue
from supy.data_model.validation.catalogue import RuleMetadata, RulesRegistry
from supy.data_model.validation.catalogue.field_paths import field_paths
from supy.data_model.validation.derived_fields import (
    DERIVED_BY_DEFAULT,
    DOC_DERIVED_DEFAULT,
)
from supy.data_model.validation.read_conditions import NEVER, Atom, Condition

pytestmark = [pytest.mark.tooling, pytest.mark.contract("C-VALID", "C-TOOLING")]

PROJECT_ROOT = Path(__file__).resolve().parents[2]
MODULE = PROJECT_ROOT / "docs/rulebook_field_coverage.py"


def _load_module():
    spec = importlib.util.spec_from_file_location(MODULE.stem, MODULE)
    assert spec is not None
    assert spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    sys.modules[spec.name] = module
    spec.loader.exec_module(module)
    return module


coverage = _load_module()

CO2_POINT_SOURCE = (
    "sites.*.properties.anthropogenic_emissions.co2.emission_co2_point_source"
)
#: A field on the page's list of those with neither a limit nor a rule.
UNGUARDED = "sites.*.initial_states.dectr.gdd_id"


def _page(catalogue: Mapping[str, RuleMetadata]) -> str:
    return "\n".join(coverage.render_field_coverage_page(catalogue, str))


def _tables(page: str) -> dict[str, list[list[str]]]:
    """Return the rows of each field table by the block it is about."""
    tables: dict[str, list[list[str]]] = {}
    for title, body in re.findall(
        r"^(Top-level fields|Fields of ``[^`]+``)\n-+\n(.*?)(?=^[^\n]+\n-{3,}$|\Z)",
        page,
        re.DOTALL | re.MULTILINE,
    ):
        block = "".join(re.findall(r"``(.+)``", title)).replace("[*]", ".*")
        rows = [
            [cell.removeprefix("     - ") for cell in row.split("\n") if cell]
            for row in body.split("   * - ")[2:]
        ]
        tables[block] = rows
    return tables


def _fields_of(block: str, cell: str) -> tuple[str, ...]:
    pattern = cell.strip("`").replace("[*]", ".*")
    return field_paths(f"{block}.{pattern}" if block else pattern)


def test_every_field_has_exactly_one_row() -> None:
    """No field is missing from the tables, and none is listed twice."""
    tables = _tables(_page(RulesRegistry.catalogue()))
    listed = Counter(
        field
        for block, rows in tables.items()
        for row in rows
        for field in _fields_of(block, row[0])
    )
    assert set(listed) == schema_fields()
    assert set(listed.values()) == {1}


def test_physics_guidance_matches_the_sample(sample_yaml_path: Path) -> None:
    """Each field points to the entry a reader can edit in the shipped YAML."""
    sample = yaml.safe_load(sample_yaml_path.read_text(encoding="utf-8"))
    page = _page(RulesRegistry.catalogue())
    section = page.split("Fields of ``model.physics``", 1)[1]
    guide = section.split(".. list-table::", 1)[0]

    for field, path in (
        ("laimethod", "leaf_area_index"),
        ("snow_use", "snow"),
        ("ohm_inc_qf", "storage_heat.ohm.include_qf"),
        ("sw_dn_direct_frac", "kdown_split_method.constant.sw_dn_direct_frac"),
    ):
        value = sample["model"]["physics"]
        for key in path.split("."):
            value = value[key]
        if isinstance(value, bool):
            value = str(value).lower()
        entry = f"{path}: {value}"
        assert re.search(rf"``{field}``[^`]*``{re.escape(entry)}``", guide)

    assert re.search(r"``storage_heat: dyohm_building``[^`]*``ohm_inc_qf``", guide)


def test_a_row_shows_what_is_declared_for_each_of_its_fields() -> None:
    """Joining fields into one row must not lend a field another one's checks."""
    catalogue = RulesRegistry.catalogue()
    for block, rows in _tables(_page(catalogue)).items():
        for field_cell, _, _, alone, together in rows:
            for field in _fields_of(block, field_cell):
                for cell, kinds in (
                    (alone, ("judges_alone", "judges_on_load")),
                    (together, ("judges_together",)),
                ):
                    shown = set() if cell == "-" else set(cell.split(", "))
                    assert shown == {
                        rule_id
                        for rule_id, meta in catalogue.items()
                        if any(field in getattr(meta, kind) for kind in kinds)
                    }, (field, kinds)


def test_the_gap_list_follows_the_declarations() -> None:
    """A field leaves the list as soon as one rule judges it, and only then."""
    catalogue = dict(RulesRegistry.catalogue())

    def unguarded() -> set[str]:
        return {f.path for f in coverage.field_coverage(catalogue) if f.unguarded}

    before = unguarded()
    assert UNGUARDED in before
    # A limit, a rule, or no scheme that reads the field each take it off.
    assert "sites.*.initial_states.dectr.decidcap_id" not in before
    assert "sites.*.properties.land_cover.paved.sfr" not in before
    assert "sites.*.properties.land_cover.paved.soil_density" not in before

    catalogue["uses_it"] = RuleMetadata(rule_id="uses_it", reads=(UNGUARDED,))
    assert unguarded() == before
    holder = UNGUARDED.rpartition(".")[0]
    catalogue["asks_for_block"] = RuleMetadata(
        rule_id="asks_for_block", judges_alone=(holder,)
    )
    assert unguarded() == before
    catalogue["judges_it"] = RuleMetadata(
        rule_id="judges_it", judges_together=(UNGUARDED,)
    )
    assert unguarded() == before - {UNGUARDED}


def test_the_gap_list_on_the_page_is_complete() -> None:
    """The table and the two sentences below it name every unguarded field."""
    catalogue = RulesRegistry.catalogue()
    page = _page(catalogue)
    section = page.split("Fields with neither a limit nor a rule\n---", 1)[1]
    section = section.split("\nTop-level fields\n---", 1)[0]
    named = re.findall(r"^   \* - ``(.+)``$", section, re.MULTILINE)
    for sentence in re.findall(r"^Another \d+ .*$", section, re.MULTILINE):
        named += re.findall(r"``(.+?)``", sentence)
    listed = [field for cell in named for field in _fields_of("", cell)]
    expected = {f.path for f in coverage.field_coverage(catalogue) if f.unguarded}
    assert sorted(listed) == sorted(expected)


def _worked_out_rows(page: str) -> dict[str, str]:
    """Return how each field is worked out, from the table about those fields."""
    title = "Fields whose value can be worked out"
    section = page.split(f"{title}\n---", 1)[1].split("\nThe table is not", 1)[0]
    return {
        field: how
        for cell, how in re.findall(r"^   \* - ``(.+)``\n     - (.+)$", section, re.M)
        for field in _fields_of("", cell)
    }


def test_the_page_says_how_each_registered_value_is_worked_out() -> None:
    """Every register entry and relation reaches the table, and nothing else does."""
    page = _page(RulesRegistry.catalogue())
    rows = _worked_out_rows(page)
    states = "sites.*.initial_states"
    sources = {
        (model, name): source
        for register in (DOC_DERIVED_DEFAULT, DERIVED_BY_DEFAULT)
        for model, names in register.items()
        for name, source in names.items()
    }
    expected = {
        path: f"From {sources[model, path.rpartition('.')[2]]}."
        for model, paths in {
            "StorageDrainParams": field_paths(
                "sites.*.properties.land_cover.<surface>.storage_drain_params.store_cap"
            ),
            "InitialStateEvetr": (f"{states}.evetr.alb_id",),
            "InitialStateDectr": (f"{states}.dectr.alb_id",),
            "InitialStateGrass": (f"{states}.grass.alb_id",),
            "OutputControl": field_paths(
                "model.control.output.{dir,freq,groups,timestamp_reference}"
            ),
            "StebbsProperties": (
                "sites.*.properties.stebbs.temperature_air_indoor_initial",
            ),
            "VerticalLayers": ("sites.*.properties.vertical_layers.veg_ext",),
            "ModelControl": field_paths("model.control.{start_time,end_time}"),
            "SUEWSConfig": ("schema_version",),
        }.items()
        for path in paths
    }
    # The production relations are the third source (#2933).
    expected |= {
        path: f"{relation.description}."
        for relation in get_default_registry()
        for pattern in relation.writes
        for path in field_paths(pattern)
    }
    assert rows == expected
    marked = {
        field
        for block, table in _tables(page).items()
        for cell, type_cell, *_ in table
        if type_cell.endswith("worked out)")
        for field in _fields_of(block, cell)
    }
    assert marked == set(expected)


def test_a_default_that_stands_for_another_value_is_quoted() -> None:
    """The text names the default that the data model declares today."""
    declared = {
        (node.owner.__name__, node.name): node.owner.model_fields[node.name].default
        for node in coverage._field_nodes().values()
    }
    for model, names in DERIVED_BY_DEFAULT.items():
        for name, source in names.items():
            default = declared[model, name]
            values = default if isinstance(default, list) else [default]
            for value in values:
                text = value.value if isinstance(value, Enum) else f"{value:g}"
                assert f"``{text}``" in source, (model, name)


def _relation(path: str) -> RelationRegistry:
    return RelationRegistry([
        ParameterRelation(
            relation_id="tried",
            rule_id="tried",
            description="Mean over the roofs",
            reads=(),
            writes=(path,),
            depends_on=(),
            apply=lambda _: RelationOutcome(),
        )
    ])


@pytest.mark.parametrize(
    ("written", "fields"),
    [
        ("sites[0].properties.land_cover.bldgs.alb", "land_cover.bldgs.alb"),
        ("sites.*.properties.land_cover.*.sfr", "land_cover.<surface>.sfr"),
        ("sites[*].properties.vertical_layers.height[1]", "vertical_layers.height"),
    ],
)
def test_a_parameter_relation_reaches_the_page(
    written: str, fields: str, monkeypatch
) -> None:
    """A relation is listed for the fields it writes, however it names them."""
    monkeypatch.setattr(coverage, "get_default_registry", lambda: _relation(written))
    rows = _worked_out_rows(_page({}))
    named = {field for field, how in rows.items() if how == "Mean over the roofs."}
    assert named == set(field_paths(f"sites.*.properties.{fields}"))


@pytest.mark.parametrize(
    "written",
    ["sites.*.properties.land_cover.bldgs", "sites.*.properties.albedo"],
)
def test_a_relation_that_names_no_field_stops_the_page(written, monkeypatch) -> None:
    monkeypatch.setattr(coverage, "get_default_registry", lambda: _relation(written))
    with pytest.raises(ValueError, match="names no field"):
        coverage.field_coverage({})


def _with_value(config: dict, field: str, value: object) -> dict:
    """Return *config* with *field* of the first site set to *value*."""
    config = deepcopy(config)
    *blocks, name = field.split(".")
    held = config
    for block in blocks:
        held = held[0] if block == "*" else held[block]
    held[name] = value
    return config


@pytest.mark.parametrize(
    ("scheme", "snow"), [("ehc", "disabled"), ("dyohm", "enabled")]
)
def test_no_rule_refuses_a_listed_field(scheme: str, snow: str, monkeypatch) -> None:
    """No rule reports a listed field that is null or far out of any range.

    Each field is tried alone in a file that loads: the data model reports a
    field against its rule only when nothing earlier has refused the file.
    """
    found: list[RuleFinding] = []
    build = StructuredRuleError.__init__

    def recording(self, findings, *args, **kwargs):
        found.extend(findings)
        build(self, findings, *args, **kwargs)

    monkeypatch.setattr(StructuredRuleError, "__init__", recording)
    config = _with_value(configurations()[scheme], "model.physics.snow", snow)
    SUEWSConfig.from_dict(deepcopy(config))

    def rules_refusing(field: str, value: float | None) -> set[str]:
        found.clear()
        with suppress(ValueError):
            SUEWSConfig.from_dict(_with_value(config, field, value))
        return {
            finding.rule_id
            for finding in found
            if (finding.path or "").replace("[0]", ".*") == field
        }

    # Judged by the data model alone, so the probe is seen to work.
    assert rules_refusing("sites.*.properties.conductance.g_t", None) == {
        "conductance_parameters_present"
    }
    for field in coverage.field_coverage(RulesRegistry.catalogue()):
        if field.unguarded and not field.internal:
            for value in (None, -1e7):
                assert not rules_refusing(field.path, value), (field.path, value)


@pytest.mark.parametrize("kind", ["judges_alone", "judges_together", "judges_on_load"])
def test_a_changed_declaration_changes_the_page(kind: str) -> None:
    """The committed page is compared with this text, so it must not hide a change."""
    catalogue = dict(RulesRegistry.catalogue())
    page = _page(catalogue)
    rule_id = "site_gridiv_unique"
    catalogue[rule_id] = replace(catalogue[rule_id], **{kind: (UNGUARDED,)})
    assert _page(catalogue) != page


def test_limits_come_from_the_schema() -> None:
    fields = {f.path: f for f in coverage.field_coverage({})}
    shown = {
        path: (fields[path].type_text, fields[path].limits)
        for path in (
            "sites.*.properties.lat",
            "sites.*.properties.stebbs.internal_shading",
            "sites.*.properties.anthropogenic_emissions.co2."
            "profile_human_activity_24hr.holiday",
            "sites.*.properties.timezone",
            CO2_POINT_SOURCE,
        )
    }
    assert list(shown.values()) == [
        ("number", "``>= -90`` and ``<= 90``"),
        ("option", "one of ``0``, ``1``, ``2``"),
        ("one entry per time of day (number)", "each ``>= 1`` and ``<= 2``"),
        # A free number is accepted beside the listed offsets.
        ("option or number", ""),
        ("number", ""),
    ]


def test_limits_written_inside_a_type_are_shown() -> None:
    """A limit on the value inside a wrapper or an optional type is the field's."""

    class Block(BaseModel):
        optional: Annotated[float, Field(ge=0, le=1)] | None = None
        wrapped: FlexibleRefValue(Annotated[float, Field(gt=2)]) = 3.0
        entries: list[Annotated[float, Field(lt=5)]] = []
        stepped: float = Field(default=0.0, multiple_of=0.5)

    fields = Block.model_fields

    def limits(name: str) -> str:
        return coverage._type_and_limits(name, fields[name])[1]

    assert limits("optional") == "``>= 0`` and ``<= 1``"
    assert limits("wrapped") == "``> 2``"
    assert limits("entries") == "each ``< 5``"
    with pytest.raises(ValueError, match="no wording for the field constraint"):
        limits("stepped")


def test_only_options_a_file_can_name_are_counted() -> None:
    fields = {f.path: f for f in coverage.field_coverage({})}
    assert fields["model.physics.storage_heat"].limits == (
        "one of ``observed``, ``ohm``, ``ehc``, ``dyohm``, ``stebbs``, "
        "``dyohm_building``"
    )
    assert fields["model.physics.net_radiation"].limits == "one of 13 options"


def _holds(atom: Atom, values: Mapping[str, object]) -> bool:
    if atom.op in {"gt", "lt"}:
        total = sum(values[path] for path in atom.paths)
        return total > atom.operand if atom.op == "gt" else total < atom.operand
    return (values[atom.paths[0]] in atom.operand) == (atom.op == "in")


def test_shortened_read_conditions_mean_the_same() -> None:
    """The page joins and drops tests; no configuration may answer differently."""
    conditions = {f.condition for f in coverage.field_coverage({})} - {NEVER}
    for condition in conditions:
        shortened: Condition = tuple(map(tuple, coverage._simplified(condition)))
        atoms = {atom for tests in condition for atom in tests}
        settings: dict[str, set] = {}
        for atom in atoms:
            for path in atom.paths:
                values = settings.setdefault(path, {0.0, 1.0})
                if atom.domain is not None:
                    settings[path] = set(atom.domain)
                elif atom.op in {"gt", "lt"}:
                    values.add(atom.operand)
        for chosen in product(*settings.values()):
            values = dict(zip(settings, chosen, strict=True))
            assert any(
                all(_holds(a, values) for a in tests) for tests in condition
            ) == (any(all(_holds(a, values) for a in tests) for tests in shortened)), (
                condition,
                values,
            )


@pytest.mark.parametrize(
    ("field", "text"),
    [
        ("sites.*.properties.timezone", "always"),
        ("sites.*.properties.land_cover.paved.soil_density", "never"),
        (
            "sites.*.properties.n_buildings",
            "roughness_sublayer is HF08; or roughness_sublayer is variable, "
            "and land_cover.bldgs.sfr < 0.6800000071525574, "
            "and land_cover.bldgs.sfr + land_cover.evetr.sfr + "
            "land_cover.dectr.sfr > 0.10000000149011612",
        ),
        (
            "sites.*.properties.land_cover.grass.resp_a",
            "emissions.co2.biogenic is rectangular, bellucco_local, "
            "bellucco_general or conductance, and land_cover.evetr.sfr + "
            "land_cover.dectr.sfr + own sfr > 0.009999999776482582, "
            "and own sfr > 0.004999999888241291",
        ),
        (
            "sites.*.properties.land_cover.bsoil.ohm_threshold_wet_dry",
            "storage_heat is not observed or ehc, and own soil_store_capacity > 0",
        ),
        (
            "sites.*.properties.vertical_layers.nlayer",
            "storage_heat is ehc; or net_radiation is spartacus",
        ),
        (
            "sites.*.properties.irrigation.faut",
            "water_use is modelled, and any of irrigation.daywat.monday, "
            "irrigation.daywat.tuesday, irrigation.daywat.wednesday, "
            "irrigation.daywat.thursday, irrigation.daywat.friday, "
            "irrigation.daywat.saturday, irrigation.daywat.sunday is 1",
        ),
    ],
)
def test_read_conditions_are_worded_as_a_file_writes_them(
    field: str, text: str
) -> None:
    condition = next(
        f.condition for f in coverage.field_coverage({}) if f.path == field
    )
    assert coverage.read_when_text(condition, field) == text
