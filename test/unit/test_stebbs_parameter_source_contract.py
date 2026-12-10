"""Pin the YAML validator-policy contract for model.physics.stebbs.parameters (#2694).

In a YAML run, the compiled kernel treats STEBBS_DEFAULT (1) and STEBBS_PROVIDED (2)
identically and runs the building parameters present in the YAML document.
On the YAML route, ``parameter_source`` / ``parameters`` is a validator-policy switch:
``default`` activates the archetype advisory checks and window-to-wall ratio 1 cleanup
suggestions, while ``provided`` skips archetype-replacement suggestions.
"""

from __future__ import annotations

import re
import warnings
from copy import deepcopy
from pathlib import Path

import pytest
import yaml

from supy._env import trv_supy_module  # ruff: ignore[import-private-name]
from supy.data_model import SUEWSConfig
from supy.data_model.core.model import StebbsPhysics
from supy.data_model.core.read_when import never
from supy.data_model.validation import validate_config

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID"),
]

_REPO_ROOT = Path(__file__).resolve().parents[2]
_SAMPLE_CONFIG = trv_supy_module / "sample_data" / "sample_config.yml"
_FORTRAN_FILES = (
    _REPO_ROOT / "src" / "suews" / "src" / "suews_ctrl_driver.f95",
    _REPO_ROOT / "src" / "suews" / "src" / "suews_phys_stebbs.f95",
)
_STEBBS_CODE_RE = re.compile(r"\b(STEBBS_DEFAULT|STEBBS_PROVIDED)\b")


def _sample_stebbs_wwr1(parameter_source: str) -> dict:
    """Return a bundled sample copy with STEBBS on, WWR=1, and the chosen source."""
    data = yaml.safe_load(_SAMPLE_CONFIG.read_text(encoding="utf-8"))
    stebbs = data["model"]["physics"]["stebbs"]
    stebbs["enabled"] = True
    stebbs.pop("parameters", None)
    stebbs["parameter_source"] = parameter_source
    data["sites"][0]["properties"]["building_archetype"]["ratio_window_to_wall"] = {"value": 1.0}
    return data


def test_stebbs_parameters_declared_unread_and_description_states_validator_policy():
    """Schema declares parameters unread by the kernel and documents validator policy."""
    # ARRANGE
    field = StebbsPhysics.model_fields["parameters"]
    extra = field.json_schema_extra or {}
    read_when = extra["read_when"]
    description = (field.description or "").lower()

    # ACT / ASSERT
    assert read_when == never()
    assert "validator" in description
    assert "yaml" in description


def test_stebbs_default_and_provided_produce_identical_df_state_parameters():
    """Only the stebbsmethod code differs in df_state between default and provided."""
    # ARRANGE
    cfg_default = SUEWSConfig.from_dict(_sample_stebbs_wwr1("default"))
    cfg_provided = SUEWSConfig.from_dict(_sample_stebbs_wwr1("provided"))

    # ACT
    with warnings.catch_warnings():
        warnings.simplefilter("ignore", UserWarning)
        df_default = cfg_default.to_df_state()
        df_provided = cfg_provided.to_df_state()

    # ASSERT
    assert int(df_default["stebbsmethod", "0"].iloc[0]) == 1
    assert int(df_provided["stebbsmethod", "0"].iloc[0]) == 2
    other_cols = [c for c in df_default.columns if c != ("stebbsmethod", "0")]
    assert df_default[other_cols].equals(df_provided[other_cols])


def test_fortran_kernel_treats_stebbs_default_and_provided_identically():
    """Fail if Fortran branches on STEBBS_DEFAULT or STEBBS_PROVIDED without the other."""
    # ARRANGE / ACT / ASSERT
    for path in _FORTRAN_FILES:
        lines = path.read_text(encoding="utf-8").splitlines()
        for idx, line in enumerate(lines, start=1):
            code = line.split("!", 1)[0]
            if "USE " in code.upper() or "PARAMETER" in code.upper():
                continue
            window = " ".join(
                src_line.split("!", 1)[0] for src_line in lines[max(0, idx - 2) : min(len(lines), idx + 2)]
            )
            found = set(_STEBBS_CODE_RE.findall(code))
            if found:
                window_found = set(_STEBBS_CODE_RE.findall(window))
                assert window_found == {"STEBBS_DEFAULT", "STEBBS_PROVIDED"}, (
                    f"{path.name}:{idx} references {found} without pairing "
                    "STEBBS_DEFAULT and STEBBS_PROVIDED; update read_when and #2694 contract"
                )


def test_validator_applies_wwr_cleanup_only_under_default_parameter_source():
    """Validator emits WWR=1 cleanup suggestions for default and omits them for provided."""
    # ARRANGE
    data_default = _sample_stebbs_wwr1("default")
    data_provided = _sample_stebbs_wwr1("provided")

    # ACT
    report_default = validate_config(deepcopy(data_default), mode="public", forcing="off", science_fixes="suggest")
    report_provided = validate_config(deepcopy(data_provided), mode="public", forcing="off", science_fixes="suggest")

    # ASSERT
    wwr_default = [s for s in report_default.suggestions if s.rule_id == "wwr_wall_window_cleanup"]
    wwr_provided = [s for s in report_provided.suggestions if s.rule_id == "wwr_wall_window_cleanup"]
    assert len(wwr_default) > 0
    assert wwr_provided == []
