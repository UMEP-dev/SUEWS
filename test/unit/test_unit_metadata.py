"""All live unit metadata must use the shared CF vocabulary or structural conditional specs.

Input fields are inspected through Pydantic, including nested annotations and
inherited fields. Forcing selectors and output factories are expanded at runtime.
Selector-dependent input fields must declare validated ``conditional_unit``
metadata rather than placeholder prose strings or exemptions.
"""

import importlib
import inspect
import pkgutil
from typing import Any, get_args

from pydantic import BaseModel
import pytest

from supy.data_model import configuration, core
from supy.data_model.core.human_activity import CO2Params
from supy.data_model.core.hydro import StorageDrainParams
from supy.data_model.core.model import GSModel, ModelPhysics
from supy.data_model.core.site import Conductance, SnowParams
from supy.data_model.core.unit_metadata import (
    CONDITIONAL_UNIT_KEY,
    ConditionalUnitCase,
    ConditionalUnitSpec,
    resolve_conditional_unit_case,
)
from supy.data_model.forcing import FORCING_REGISTRY
from supy.data_model.output import get_output_contract_catalogue
from supy.units import UnitError, parse_unit

pytestmark = [pytest.mark.unit, pytest.mark.contract("C-SCHEMA")]


def _annotation_models(annotation):
    """Walk models nested in unions, containers and reference wrappers."""
    if inspect.isclass(annotation) and issubclass(annotation, BaseModel):
        yield annotation
    for argument in get_args(annotation):
        yield from _annotation_models(argument)


def _input_unit_surfaces():
    """Inspect all input model classes and collect unit + conditional_unit metadata."""
    pending = [core.SUEWSConfig]
    for package in (core, configuration):
        modules = [package]
        modules.extend(
            importlib.import_module(info.name)
            for info in pkgutil.walk_packages(package.__path__, package.__name__ + ".")
        )
        for module in modules:
            pending.extend(
                model
                for _, model in inspect.getmembers(module, inspect.isclass)
                if issubclass(model, BaseModel)
                and model.__module__.startswith("supy.data_model.")
            )
    visited = set()
    units: dict[str, Any] = {}
    conditional_units: dict[str, tuple[type[BaseModel], str, dict[str, Any]]] = {}
    duplicates: list[str] = []
    while pending:
        model = pending.pop()
        if model in visited:
            continue
        visited.add(model)
        for name, field in model.model_fields.items():
            pending.extend(_annotation_models(field.annotation))
            extra = field.json_schema_extra
            if not isinstance(extra, dict):
                continue
            has_unit = "unit" in extra
            has_cond = CONDITIONAL_UNIT_KEY in extra
            if not (has_unit or has_cond):
                continue
            # Report a shared inherited field once under its declaring class.
            owner = next(
                cls for cls in model.__mro__ if name in inspect.get_annotations(cls)
            )
            path = f"{owner.__name__}.{name}"
            if has_unit and has_cond:
                duplicates.append(path)
                continue
            if has_unit:
                if path in units:
                    assert units[path] == extra["unit"], path
                units[path] = extra["unit"]
            if has_cond:
                if path in conditional_units:
                    assert conditional_units[path][2] == extra, path
                conditional_units[path] = (owner, name, extra)
    return units, conditional_units, sorted(set(duplicates))


def _forcing_units():
    """Include both file and runtime units, and every selector branch."""
    units = {}
    for variable in FORCING_REGISTRY.variables:
        if variable.unit is not None:
            units[f"{variable.name}.unit"] = variable.unit
        if variable.runtime_unit is not None:
            units[f"{variable.name}.runtime_unit"] = variable.runtime_unit
        for selector, unit in variable.units_by_value.items():
            units[f"{variable.name}.units_by_value[{selector}]"] = unit
    return units


def _output_units():
    """Use the expanded catalogue, including every surface and profile entry."""
    catalogue = get_output_contract_catalogue()
    return {
        f"{variable.group}.{variable.name}": variable.unit
        for variable in catalogue.variables
    }


@pytest.fixture(scope="module")
def unit_surfaces():
    """Collect the three live metadata surfaces without source parsing."""
    input_units, input_conditional, duplicates = _input_unit_surfaces()
    return {
        "units": {
            "input": input_units,
            "forcing": _forcing_units(),
            "output": _output_units(),
        },
        "input_conditional": input_conditional,
        "duplicates": duplicates,
    }


def _conditional_unit_specs(unit_surfaces):
    return {
        path: ConditionalUnitSpec.from_dict(extra[CONDITIONAL_UNIT_KEY])
        for path, (_, _, extra) in unit_surfaces["input_conditional"].items()
    }


@pytest.mark.parametrize("surface", ["input", "forcing", "output"])
def test_unit_metadata_parses(unit_surfaces, surface):
    """Every unconditional unit parses with zero field exceptions."""
    units = unit_surfaces["units"][surface]
    assert units, f"No {surface} units were traversed"
    errors = []
    for path, unit in units.items():
        try:
            parse_unit(unit)
        except UnitError as error:
            errors.append(f"{surface}.{path}: {error}")
    assert not errors, "\n".join(errors)


def test_conditional_unit_metadata_is_valid_and_complete(unit_surfaces):
    """Each such field names a selector that exists and has a unit for each of its codes."""
    assert not unit_surfaces["duplicates"], (
        "Fields must not declare both 'unit' and 'conditional_unit': "
        f"{unit_surfaces['duplicates']}"
    )
    conditional = unit_surfaces["input_conditional"]
    assert conditional, "No conditional_unit input fields were traversed"

    expected_fields = {
        "StorageDrainParams.drain_coef_1",
        "StorageDrainParams.drain_coef_2",
        "Conductance.g_q_base",
        "Conductance.g_q_shape",
        "CO2Params.traffic_rate",
    }
    assert expected_fields <= set(conditional.keys()), (
        f"Missing expected conditional-unit fields: "
        f"{sorted(expected_fields - set(conditional.keys()))}"
    )

    # ``from_dict`` refuses a malformed entry and a branch unit that does not parse.
    specs = _conditional_unit_specs(unit_surfaces)
    selectors = {
        (model.__name__, name): model.model_fields[name].json_schema_extra
        for model, name in (
            (StorageDrainParams, "drain_eq"),
            (CO2Params, "type_traffic_rate"),
            (ModelPhysics, "surface_conductance"),
        )
    }
    for path, spec in specs.items():
        assert selectors[spec.selector_model, spec.selector_field]["unit"] is None, path

    # Every non-reference field on the three models carrying conditional units
    # must carry either 'unit' or 'conditional_unit', so deleting conditional_unit
    # from any of the five fields cannot pass silently.
    for model_cls in (StorageDrainParams, Conductance, CO2Params):
        for field_name, field_info in model_cls.model_fields.items():
            if field_name == "ref":
                continue
            extra = field_info.json_schema_extra
            assert isinstance(extra, dict), f"{model_cls.__name__}.{field_name}"
            has_unit = "unit" in extra
            has_cond = CONDITIONAL_UNIT_KEY in extra
            assert has_unit ^ has_cond, (
                f"{model_cls.__name__}.{field_name} must declare exactly one of "
                "'unit' or 'conditional_unit'"
            )

    # Pin key dimensional distinctions for the five fields.
    dc1 = specs["StorageDrainParams.drain_coef_1"]
    assert dc1.selector == "drain_eq"
    assert dc1.cases["1"].kind == "formula"
    assert dc1.cases["1"].unit is None
    assert dc1.cases["1"].depends_on == ("drain_coef_2",)
    assert dc1.cases["2"].kind == "cf"
    assert dc1.cases["2"].unit == "kg m-2 h-1"
    assert dc1.cases["3"].kind == "formula"
    assert dc1.cases["3"].unit is None
    assert dc1.cases["3"].depends_on == ("drain_coef_2",)

    dc2 = specs["StorageDrainParams.drain_coef_2"]
    assert dc2.selector == "drain_eq"
    assert dc2.cases["1"].unit == "1"
    assert dc2.cases["2"].unit == "m2 kg-1"
    assert dc2.cases["3"].unit == "1"

    gqb = specs["Conductance.g_q_base"]
    assert gqb.selector == "model.physics.surface_conductance"
    assert gqb.cases.keys() == {str(code.value) for code in GSModel}
    assert gqb.cases["1"].unit == "kg g-1"
    assert gqb.cases["2"].unit == "1"

    gqs = specs["Conductance.g_q_shape"]
    assert gqs.selector == "model.physics.surface_conductance"
    assert gqs.cases.keys() == {str(code.value) for code in GSModel}
    assert gqs.cases["1"].unit == "g kg-1"
    assert gqs.cases["2"].kind == "empirical_base"
    assert gqs.cases["2"].unit is None
    assert gqs.cases["2"].basis_unit == "g kg-1"
    assert gqs.cases["2"].log_unit == "kg g-1"

    tr = specs["CO2Params.traffic_rate"]
    assert tr.selector == "type_traffic_rate"
    assert tr.cases["1"].unit == "km m-2 d-1"
    assert tr.cases["2"].unit == "km d-1"

    # Branch resolution unwraps scalars, integral floats, strings, and enums.
    assert resolve_conditional_unit_case(tr.to_schema_dict(), 1.0) == tr.cases["1"]
    assert resolve_conditional_unit_case(tr.to_schema_dict(), "2") == tr.cases["2"]
    assert resolve_conditional_unit_case(dc1.to_schema_dict(), 0) is None


def test_unit_metadata_cf_units_when_available(unit_surfaces):
    """Cross-check all CF strings (static and conditional) with UDUNITS when available."""
    cf_units = pytest.importorskip(
        "cf_units",
        reason="Optional UDUNITS cross-check requires cf_units; no runtime dependency",
    )
    for surface, units in unit_surfaces["units"].items():
        for path, text in units.items():
            unit = parse_unit(text)
            if not unit.is_no_unit:
                parsed = cf_units.Unit(text)
                assert not parsed.is_unknown(), f"{surface}.{path}: {text}"
                assert not parsed.is_no_unit(), f"{surface}.{path}: {text}"

    for path, spec in _conditional_unit_specs(unit_surfaces).items():
        for case in spec.cases.values():
            for text in (case.unit, case.basis_unit, case.log_unit, *case.base_units):
                if text is not None:
                    parsed = cf_units.Unit(text)
                    assert not parsed.is_unknown(), f"input.{path}: {text}"
                    assert not parsed.is_no_unit(), f"input.{path}: {text}"


def test_incomplete_conditional_unit_is_refused():
    extra = Conductance.model_fields["g_q_base"].json_schema_extra
    entry = extra[CONDITIONAL_UNIT_KEY]
    for key in entry.keys() - {"activation_note"}:
        with pytest.raises(ValueError, match="missing required keys"):
            ConditionalUnitSpec.from_dict({k: v for k, v in entry.items() if k != key})


_SCALED = {"basis_unit": "g kg-1", "log_unit": "kg g-1"}


@pytest.mark.parametrize(
    "case,message",
    [
        ({"kind": "cf", "unit": "equation-dependent"}, "not in the SUEWS unit vocab"),
        # The unit follows from another coefficient, so none may be stated.
        (
            {
                "kind": "formula",
                "unit": "kg m-2 h-1",
                "base_units": ("kg m-2", "h"),
                "depends_on": ("drain_coef_2",),
            },
            "must not invent a fixed CF unit",
        ),
        ({"kind": "empirical_base", "unit": "1", **_SCALED}, "must not invent a fixed"),
        (
            {"kind": "empirical_base", **_SCALED, "log_unit": "kg kg-1"},
            "exact reciprocal",
        ),
    ],
)
def test_wrong_branch_unit_is_refused(case, message):
    ConditionalUnitCase(
        label="right", kind="empirical_base", formula="f", expression="base", **_SCALED
    )
    with pytest.raises((UnitError, ValueError), match=message):
        ConditionalUnitCase(label="wrong", formula="f", expression="base", **case)


def test_snow_removal_limit_metadata_matches_swe_mm_and_exported_schema():
    """Snow removal limits advertise SWE in mm in Pydantic metadata and the exported schema."""
    # ARRANGE
    exported_snow_props = configuration.generate_json_schema()["$defs"]["SnowParams"][
        "properties"
    ]
    live_snow_props = core.SUEWSConfig.model_json_schema()["$defs"]["SnowParams"][
        "properties"
    ]

    # ACT / ASSERT
    for field_name in ("snow_depth_limit_building", "snow_depth_limit_paved"):
        field = SnowParams.model_fields[field_name]
        extra = field.json_schema_extra
        assert isinstance(extra, dict)
        assert field.default == pytest.approx(0.1)
        assert extra["unit"] == "mm"
        desc_lower = (field.description or "").lower()
        assert "snow water equivalent" in desc_lower
        assert "mm" in desc_lower
        assert "snow depth" not in desc_lower
        assert "metre" not in desc_lower
        assert "meter" not in desc_lower
        display_lower = str(extra.get("display_name", "")).lower()
        assert "snow water equivalent" in display_lower
        assert "snow depth" not in display_lower

        for props in (live_snow_props, exported_snow_props):
            prop = props[field_name]
            assert prop["unit"] == "mm"
            assert prop["default"] == pytest.approx(0.1)
            assert prop["description"] == field.description
            assert prop["display_name"] == extra["display_name"]
