"""Test output configuration functionality."""

import pytest
from pydantic import ValidationError
from supy.data_model.core.model import (
    ModelControl,
    OutputControl,
    OutputFormat,
    Model,
    ModelPhysics,
)
from supy.data_model.core.config import SUEWSConfig
from pathlib import Path
import yaml

pytestmark = [pytest.mark.unit, pytest.mark.contract("C-VALID", "C-MIGRATE")]


def test_output_control_creation():
    """Test creating OutputControl objects."""
    # Default config
    config = OutputControl()
    assert config.format == OutputFormat.TXT
    assert config.freq is None
    assert config.groups is None
    assert config.dir is None

    # Custom config
    config = OutputControl(
        format=OutputFormat.PARQUET, freq=1800, groups=["SUEWS", "DailyState", "ESTM"]
    )
    assert config.format == OutputFormat.PARQUET
    assert config.freq == 1800
    assert config.groups == ["SUEWS", "DailyState", "ESTM"]
    assert config.dir is None

    # Custom config with directory
    config = OutputControl(format=OutputFormat.TXT, freq=3600, dir="./output_dir")
    assert config.format == OutputFormat.TXT
    assert config.freq == 3600
    assert config.dir == "./output_dir"


def test_output_control_validation():
    """Test OutputControl validation."""
    # Valid groups
    config = OutputControl(groups=["SUEWS", "DailyState"])
    assert config.groups == ["SUEWS", "DailyState"]

    # Invalid groups should raise error
    with pytest.raises(ValueError, match="Invalid output groups"):
        OutputControl(groups=["SUEWS", "InvalidGroup"])


def test_modelcontrol_accepts_new_output_subobject():
    """The new ``output:`` sub-object replaces ``output_file:``."""
    mc = ModelControl(output={"format": "parquet", "freq": 3600, "dir": "./out"})
    assert mc.output.format == OutputFormat.PARQUET
    assert mc.output.freq == 3600
    assert mc.output.dir == "./out"


def test_modelcontrol_output_file_alias_emits_deprecation_warning():
    """Reading ``output_file`` returns ``output`` and emits a DeprecationWarning.

    The alias is retained for the gh#1372 -> 2026.6 migration window so
    external Python consumers (UMEP postprocessor, etc.) keep working.
    """
    import warnings

    mc = ModelControl(output={"format": "txt", "freq": 3600, "dir": "./out"})
    with warnings.catch_warnings(record=True) as caught:
        warnings.simplefilter("always")
        legacy = mc.output_file
    assert legacy is mc.output
    assert any(
        issubclass(w.category, DeprecationWarning)
        and "model.control.output_file" in str(w.message)
        for w in caught
    )


@pytest.mark.parametrize(
    "legacy",
    [{"format": "txt", "freq": 1800, "path": "./legacy_out"}, "output.txt"],
    ids=["dict", "string"],
)
def test_modelcontrol_legacy_output_file_refused(legacy):
    """The loader reads only ``output:``; the old ``output_file:`` key is refused."""
    with pytest.raises(ValidationError, match="output_file"):
        ModelControl(output_file=legacy)


def test_converter_moves_legacy_output_file_dict():
    """``suews convert`` moves the old ``output_file:`` dict to ``output:``."""
    from supy.util.converter.yaml_upgrade import _apply_output_subobject_restructure

    cfg = {"model": {"control": {"output_file": {
        "format": "txt", "freq": 1800, "groups": ["SUEWS", "DailyState"], "path": "./legacy_out",
    }}}}
    mc = ModelControl(**_apply_output_subobject_restructure(cfg)["model"]["control"])
    assert mc.output.format == OutputFormat.TXT
    assert mc.output.freq == 1800
    assert mc.output.groups == ["SUEWS", "DailyState"]
    assert mc.output.dir == "./legacy_out"


def test_converter_drops_legacy_output_file_string_and_prefers_output():
    """The string form is dropped; with both keys, ``output:`` wins."""
    from supy.util.converter.yaml_upgrade import _apply_output_subobject_restructure

    cfg = {"model": {"control": {"output_file": "output.txt"}}}
    mc = ModelControl(**_apply_output_subobject_restructure(cfg)["model"]["control"])
    assert mc.output.format == OutputFormat.TXT
    assert mc.output.dir is None

    cfg = {"model": {"control": {
        "output": {"format": "parquet", "freq": 3600, "dir": "./new"},
        "output_file": {"format": "txt", "path": "./old"},
    }}}
    mc = ModelControl(**_apply_output_subobject_restructure(cfg)["model"]["control"])
    assert mc.output.format == OutputFormat.PARQUET
    assert mc.output.dir == "./new"


_MINIMAL_SITE = {
    "properties": {
        "lat": 51.5,
        "lng": -0.1,
        "alt": 40.0,
        "timezone": 0,
        "surfacearea": 100.0,
        "z": 40.0,
        "z0m_in": 1.0,
        "zdm_in": 5.0,
        "pipecapacity": 100.0,
        "runofftowater": 0.1,
    }
}


def test_frequency_validation():
    """Test output frequency validation against timestep."""
    # Valid: freq is multiple of tstep.
    config = SUEWSConfig(
        sites=[_MINIMAL_SITE], model={"control": {"tstep": 300, "output": {"freq": 3600}}}
    )
    assert config.model.control.tstep == 300
    assert config.model.control.output.freq == 3600

    # Invalid: freq not multiple of tstep.
    with pytest.raises(ValueError, match="must be a multiple of timestep"):
        SUEWSConfig(
            sites=[_MINIMAL_SITE],
            model={
                "control": {
                    "tstep": 300,
                    "output": {"freq": 1000},  # not a multiple of 300
                }
            },
        )


def test_yaml_output_config():
    """Test loading output config from YAML."""
    yaml_content = """
model:
  control:
    tstep: 300
    output:
      format: parquet
      freq: 1800
      groups:
        - SUEWS
        - DailyState
        - ESTM
"""

    from supy.data_model.core import SUEWSConfig

    config_dict = yaml.safe_load(yaml_content)
    config_dict["sites"] = [_MINIMAL_SITE]
    config = SUEWSConfig(**config_dict)

    assert isinstance(config.model.control.output, OutputControl)
    assert config.model.control.output.format == OutputFormat.PARQUET
    assert config.model.control.output.freq == 1800
    assert config.model.control.output.groups == ["SUEWS", "DailyState", "ESTM"]
    assert config.model.control.output.dir is None


def test_yaml_output_config_with_dir():
    """Test loading output config with ``dir:`` from YAML."""
    yaml_content = """
model:
  control:
    tstep: 300
    output:
      format: txt
      freq: 3600
      dir: "./Output"
      groups:
        - SUEWS
        - DailyState
"""

    from supy.data_model.core import SUEWSConfig

    config_dict = yaml.safe_load(yaml_content)
    config_dict["sites"] = [_MINIMAL_SITE]
    config = SUEWSConfig(**config_dict)

    assert isinstance(config.model.control.output, OutputControl)
    assert config.model.control.output.format == OutputFormat.TXT
    assert config.model.control.output.freq == 3600
    assert config.model.control.output.dir == "./Output"
    assert config.model.control.output.groups == ["SUEWS", "DailyState"]
