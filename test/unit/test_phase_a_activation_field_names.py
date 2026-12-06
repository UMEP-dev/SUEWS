"""Phase A activation field-name sets name real fields of the models they gate.

``phase_a.py`` keeps hand-written sets of field names that are skipped when a
scheme is switched off. A name that is not a field of the gated model matches
nothing, so the gate silently stops covering the field it was written for
(gh#2660: three biogenic CO2 names carried an extra underscore).

Verifies:
- every name in each set is a field of every model class the set gates, either
  directly or through a legacy spelling registered in ``RAW_YAML_FIELD_RENAMES``;
- with biogenic CO2 switched off, the dry-run library path reports a malformed
  value in each formerly misspelt field once, through the typed check alone, as
  it does for a correctly listed field; with biogenic CO2 on the schema check
  reports it as well.
"""

from __future__ import annotations

from pathlib import Path

import pytest

from supy._env import trv_supy_module
from supy.cmd.validate_config import validate_single_file
from supy.data_model.configuration.publisher import generate_json_schema
from supy.data_model.core._yaml_io import safe_dump_yaml, safe_load_yaml
from supy.data_model.core.field_renames import RAW_YAML_FIELD_RENAMES
from supy.data_model.core.model import ModelPhysics
from supy.data_model.core.site import (
    DectrProperties,
    EvetrProperties,
    GrassProperties,
)
from supy.data_model.core.surface import (
    BldgsProperties,
    BsoilProperties,
    PavedProperties,
    VerticalLayers,
    WaterProperties,
)
from supy.data_model.validation.pipeline import phase_a

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID", "C-ERROR"),
]

_VEGETATED = (EvetrProperties, DectrProperties, GrassProperties)
_ALL_SURFACES = (
    PavedProperties,
    BldgsProperties,
    *_VEGETATED,
    BsoilProperties,
    WaterProperties,
)

# Each Phase A activation set with the model classes whose fields it gates.
_GATED_MODELS = {
    "_BIOGENIC_CO2_SURFACE_FIELDS": _VEGETATED,
    "_OHM_SURFACE_FIELDS": _ALL_SURFACES,
    "_SNOW_SURFACE_FIELDS": _ALL_SURFACES,
    "_EHC_IMPLICIT_PHYSICS_FIELDS": (ModelPhysics,),
    "_SPARTACUS_ONLY_VL_FIELDS": (VerticalLayers,),
}
_SET_MEMBERS = [
    pytest.param(set_name, name, models, id=f"{set_name}:{name}")
    for set_name, models in _GATED_MODELS.items()
    for name in sorted(getattr(phase_a, set_name))
]

# A biogenic CO2 field the set has always listed correctly, and the three
# that gh#2660 found listed under names the schema does not have.
_CONTROL_FIELD = "alpha_bio_co2"
_FORMERLY_MISSPELT_FIELDS = ("alpha_enh_bioco2", "beta_enh_bioco2", "min_res_bioco2")
_EMISSIONS_BIOGENIC_OFF = 2
_EMISSIONS_BIOGENIC_ON = 11
_MALFORMED = {"value": "not-a-number"}


@pytest.mark.parametrize(("set_name", "name", "models"), _SET_MEMBERS)
def test_activation_set_name_is_a_field_of_the_gated_models(set_name, name, models):
    """A name is a schema field, or a registered legacy spelling of one."""
    current = RAW_YAML_FIELD_RENAMES.get(name, name)

    missing = [cls.__name__ for cls in models if current not in cls.model_fields]

    assert not missing, (
        f"phase_a.{set_name} lists {name!r} (current spelling {current!r}), "
        f"which is not a field of {', '.join(missing)}"
    )
    assert current in getattr(phase_a, set_name), (
        f"phase_a.{set_name} lists the legacy spelling {name!r} without its "
        f"current name {current!r}, which is the one a normalised document carries"
    )


@pytest.fixture(scope="module")
def json_schema() -> dict:
    return generate_json_schema()


def _dry_run_errors(
    tmp_path: Path, schema: dict, *, emissions: int, field: str
) -> tuple[list[tuple[str, str]], list[tuple[str, str]]]:
    """Return the (schema-check, typed-check) errors as (code, message) pairs.

    Writes the bundled sample with ``emissions`` set to the given code and a
    malformed value in ``grass.<field>``, then runs the dry-run library path.
    A schema-check error carries the JSON path of the offending node in its
    ``field``; the typed check reports one ``VALIDATION_FAILED`` without it.
    """
    sample = trv_supy_module / "sample_data" / "sample_config.yml"
    config = safe_load_yaml(sample.read_text(encoding="utf-8"))
    config["model"]["physics"]["emissions"] = {"value": emissions}
    grass = config["sites"][0]["properties"]["land_cover"]["grass"]
    assert field in grass, f"sample config lacks grass.{field}"
    grass[field] = dict(_MALFORMED)
    path = tmp_path / f"malformed_{field}_{emissions}.yml"
    path.write_text(safe_dump_yaml(config), encoding="utf-8")

    is_valid, errors = validate_single_file(path, schema, show_details=False)

    assert not is_valid, f"a malformed grass.{field} must not validate"
    schema_errors, typed_errors = [], []
    for error in errors:
        pair = (error.code.name, error.message)
        (schema_errors if error.field else typed_errors).append(pair)
    return schema_errors, typed_errors


def _assert_one_typed_error_naming(field: str, typed_errors) -> None:
    """The typed check reports the malformed value once, by its path."""
    assert [code for code, _ in typed_errors] == ["VALIDATION_FAILED"], typed_errors
    message = typed_errors[0][1]
    assert f"land_cover.grass.{field}." in message, message
    assert "float_parsing" in message, message


@pytest.mark.parametrize("field", (_CONTROL_FIELD, *_FORMERLY_MISSPELT_FIELDS))
def test_dry_run_reports_malformed_biogenic_field_once_when_biogenic_is_off(
    tmp_path, json_schema, field
):
    """With biogenic CO2 off, no biogenic field reaches the schema check."""
    schema_errors, typed_errors = _dry_run_errors(
        tmp_path, json_schema, emissions=_EMISSIONS_BIOGENIC_OFF, field=field
    )

    assert schema_errors == []
    _assert_one_typed_error_naming(field, typed_errors)


@pytest.mark.parametrize("field", (_CONTROL_FIELD, *_FORMERLY_MISSPELT_FIELDS))
def test_dry_run_schema_check_sees_biogenic_field_when_biogenic_is_on(
    tmp_path, json_schema, field
):
    """With biogenic CO2 on, the schema check reports the malformed field too."""
    schema_errors, typed_errors = _dry_run_errors(
        tmp_path, json_schema, emissions=_EMISSIONS_BIOGENIC_ON, field=field
    )

    assert [code for code, _ in schema_errors] == ["INVALID_VALUE"], schema_errors
    _assert_one_typed_error_naming(field, typed_errors)
