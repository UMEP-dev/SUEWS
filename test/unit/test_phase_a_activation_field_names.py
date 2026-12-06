"""The dry run's activation field-name sets name real fields of the models they gate.

The dry run (``cmd/validate_config.py``) keeps hand-written sets of field
names that it removes when a scheme is switched off; they were Phase A's
until the pre-check moved to the read conditions on the schema (gh#2686). A name that is not a field of the gated model matches
nothing, so the gate silently stops covering the field it was written for
(gh#2660: three biogenic CO2 names carried an extra underscore).

Verifies:
- every name in each set is a field of every model class the set gates, either
  directly or through a legacy spelling registered in ``RAW_YAML_FIELD_RENAMES``;
- with biogenic CO2 switched off, the dry-run library path reports a malformed
  value in each formerly misspelt field once, through the typed check alone, as
  it does for a correctly listed field; with biogenic CO2 on the schema check
  reports it as well, at the field's own path;
- a quoted number, which the typed check coerces and the schema check rejects,
  is therefore accepted in those fields with biogenic CO2 off and rejected with
  it on, again as for a correctly listed field;
- the two commands that run that path, ``suews validate --dry-run`` and
  ``suews validate -p C --dry-run``, give the same outcome for the formerly
  misspelt fields as for a correctly listed one.
"""

from __future__ import annotations

import json
from pathlib import Path

from click.testing import CliRunner
import pytest

from supy._env import trv_supy_module
from supy.cmd.json_output import ErrorCode
from supy.cmd.suews_cli import cli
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
from supy.cmd import validate_config as dry_run_module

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
    for name in sorted(getattr(dry_run_module, set_name))
]

# A biogenic CO2 field the set has always listed correctly, and the three
# that gh#2660 found listed under names the schema does not have.
_CONTROL_FIELD = "alpha_bio_co2"
_FORMERLY_MISSPELT_FIELDS = ("alpha_enh_bioco2", "beta_enh_bioco2", "min_res_bioco2")
_EMISSIONS_BIOGENIC_OFF = 2
_EMISSIONS_BIOGENIC_ON = 11
_MALFORMED = "not-a-number"
# A string the typed float field coerces but the JSON Schema check rejects.
_QUOTED_NUMBER = "0.9"
_BIOGENIC_FIELDS = (_CONTROL_FIELD, *_FORMERLY_MISSPELT_FIELDS)


@pytest.mark.parametrize(("set_name", "name", "models"), _SET_MEMBERS)
def test_activation_set_name_is_a_field_of_the_gated_models(set_name, name, models):
    """A name is a schema field, or a registered legacy spelling of one."""
    current = RAW_YAML_FIELD_RENAMES.get(name, name)

    missing = [cls.__name__ for cls in models if current not in cls.model_fields]

    assert not missing, (
        f"validate_config.{set_name} lists {name!r} (current spelling {current!r}), "
        f"which is not a field of {', '.join(missing)}"
    )
    assert current in getattr(dry_run_module, set_name), (
        f"validate_config.{set_name} lists the legacy spelling {name!r} without its "
        f"current name {current!r}, which is the one a normalised document carries"
    )


@pytest.fixture(scope="module")
def json_schema() -> dict:
    return generate_json_schema()


def _write_sample(tmp_path: Path, *, emissions: int, field: str, value: str) -> Path:
    """Write the bundled sample with one emissions code and one altered field."""
    sample = trv_supy_module / "sample_data" / "sample_config.yml"
    config = safe_load_yaml(sample.read_text(encoding="utf-8"))
    config["model"]["physics"]["emissions"] = {"value": emissions}
    grass = config["sites"][0]["properties"]["land_cover"]["grass"]
    assert field in grass, f"sample config lacks grass.{field}"
    grass[field] = {"value": value}
    path = tmp_path / f"{field}_{emissions}.yml"
    path.write_text(safe_dump_yaml(config), encoding="utf-8")
    return path


def _dry_run(tmp_path: Path, schema: dict, *, emissions: int, field: str, value: str):
    """Return (is_valid, schema-check errors, typed-check errors) of a dry run.

    Runs the library path both dry-run commands call. The two checks are told
    apart by what they report: the schema check an ``INVALID_VALUE``, the typed
    check a ``VALIDATION_FAILED`` whose details name pydantic. Any other error
    fails the helper, so neither list can hide an unrelated failure.
    """
    path = _write_sample(tmp_path, emissions=emissions, field=field, value=value)

    is_valid, errors = validate_single_file(path, schema, show_details=False)

    schema_errors, typed_errors, other = [], [], []
    for error in errors:
        details = error.details or {}
        if error.code is ErrorCode.INVALID_VALUE:
            schema_errors.append(error)
        elif (
            error.code is ErrorCode.VALIDATION_FAILED
            and details.get("validation_type") == "pydantic"
        ):
            typed_errors.append(error)
        else:
            other.append(error)
    assert not other, [(error.code.name, error.message) for error in other]
    return is_valid, schema_errors, typed_errors


def _assert_one_schema_error_at(field: str, schema_errors) -> None:
    """The schema check reports the value once, at the field's own path."""
    assert len(schema_errors) == 1, [error.message for error in schema_errors]
    reported_path = schema_errors[0].field or ""
    assert reported_path.endswith(f"land_cover -> grass -> {field}"), reported_path


def _assert_one_typed_error_naming(field: str, typed_errors) -> None:
    """The typed check reports the malformed value once, by its path."""
    assert len(typed_errors) == 1, [error.message for error in typed_errors]
    message = typed_errors[0].message
    assert f"land_cover.grass.{field}." in message, message
    assert "float_parsing" in message, message


@pytest.mark.parametrize("field", _BIOGENIC_FIELDS)
def test_dry_run_reports_malformed_biogenic_field_once_when_biogenic_is_off(
    tmp_path, json_schema, field
):
    """With biogenic CO2 off, no biogenic field reaches the schema check."""
    is_valid, schema_errors, typed_errors = _dry_run(
        tmp_path,
        json_schema,
        emissions=_EMISSIONS_BIOGENIC_OFF,
        field=field,
        value=_MALFORMED,
    )

    assert not is_valid
    assert schema_errors == []
    _assert_one_typed_error_naming(field, typed_errors)


@pytest.mark.parametrize("field", _BIOGENIC_FIELDS)
def test_dry_run_schema_check_sees_biogenic_field_when_biogenic_is_on(
    tmp_path, json_schema, field
):
    """With biogenic CO2 on, the schema check reports the malformed field too."""
    is_valid, schema_errors, typed_errors = _dry_run(
        tmp_path,
        json_schema,
        emissions=_EMISSIONS_BIOGENIC_ON,
        field=field,
        value=_MALFORMED,
    )

    assert not is_valid
    _assert_one_schema_error_at(field, schema_errors)
    _assert_one_typed_error_naming(field, typed_errors)


@pytest.mark.parametrize("field", _BIOGENIC_FIELDS)
def test_dry_run_accepts_quoted_number_in_biogenic_field_when_biogenic_is_off(
    tmp_path, json_schema, field
):
    """An unused biogenic field is not held to the schema's strict typing."""
    is_valid, schema_errors, typed_errors = _dry_run(
        tmp_path,
        json_schema,
        emissions=_EMISSIONS_BIOGENIC_OFF,
        field=field,
        value=_QUOTED_NUMBER,
    )

    assert is_valid
    assert schema_errors == []
    assert typed_errors == []


@pytest.mark.parametrize("field", _BIOGENIC_FIELDS)
def test_dry_run_rejects_quoted_number_in_biogenic_field_when_biogenic_is_on(
    tmp_path, json_schema, field
):
    """A biogenic field in use is held to the schema's strict typing."""
    is_valid, schema_errors, typed_errors = _dry_run(
        tmp_path,
        json_schema,
        emissions=_EMISSIONS_BIOGENIC_ON,
        field=field,
        value=_QUOTED_NUMBER,
    )

    assert not is_valid
    _assert_one_schema_error_at(field, schema_errors)
    assert typed_errors == []


def _validate_command(tmp_path: Path, pipeline_args, *, field: str, value: str):
    """Run ``suews validate --dry-run`` on the sample with biogenic CO2 off.

    Returns the exit code and the JSON envelope the command prints.
    """
    path = _write_sample(
        tmp_path, emissions=_EMISSIONS_BIOGENIC_OFF, field=field, value=value
    )
    args = ["validate", str(path), *pipeline_args, "--dry-run"]
    args += ["--forcing", "off", "--format", "json"]

    result = CliRunner().invoke(cli, args)

    assert "Traceback" not in result.output, result.output
    return result.exit_code, json.loads(result.stdout)


# The default pipeline, and the configuration-only pipeline: the two commands
# whose dry run strips unused fields before the schema check.
_DRY_RUN_COMMANDS = [
    pytest.param((), id="default"),
    pytest.param(("-p", "C"), id="pipeline-C"),
]


@pytest.mark.parametrize("pipeline_args", _DRY_RUN_COMMANDS)
@pytest.mark.parametrize("field", _BIOGENIC_FIELDS)
def test_validate_command_accepts_quoted_number_when_biogenic_is_off(
    tmp_path, pipeline_args, field
):
    """Both dry-run commands accept the file, for every biogenic field alike."""
    exit_code, envelope = _validate_command(
        tmp_path, pipeline_args, field=field, value=_QUOTED_NUMBER
    )

    assert exit_code == 0, envelope["errors"]
    assert envelope["errors"] == []


@pytest.mark.parametrize("pipeline_args", _DRY_RUN_COMMANDS)
@pytest.mark.parametrize("field", _BIOGENIC_FIELDS)
def test_validate_command_reports_malformed_value_once_when_biogenic_is_off(
    tmp_path, pipeline_args, field
):
    """Both dry-run commands report the one mistake once, and fail."""
    exit_code, envelope = _validate_command(
        tmp_path, pipeline_args, field=field, value=_MALFORMED
    )

    assert exit_code == 1, envelope
    messages = [error.get("message", "") for error in envelope["errors"]]
    assert len(messages) == 1, messages
    assert f"land_cover.grass.{field}." in messages[0], messages
