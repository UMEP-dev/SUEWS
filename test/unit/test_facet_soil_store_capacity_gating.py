"""Roof and wall ``soil_store_capacity`` where EHC resolves the facets.

gh#2575: when EHC resolves the roof and wall facets (``storage_heat`` 5 with
SPARTACUS), the engine bridge reads ``soil_store_capacity`` from each roof and
wall layer and refuses a missing, null or non-finite value
(``yaml_config.rs`` ``apply_ehc_overrides``). The field has no default, so
such a configuration used to load and pass ``suews validate``, and only the run
refused it. The Python validator now refuses it at load and at the engine
handoff, and still accepts the omission where the bridge does not read the
field (gh#2363).

Each case perturbs the ``spartacus_ehc_stebbs`` physics anchor used by the
adversarial mutation harness; one case goes through ``from_yaml`` and one
through the installed ``suews validate`` command.
"""

import copy
from importlib import import_module
from pathlib import Path
import re
import sys

from click.testing import CliRunner
import pytest
import yaml

from supy.cmd.suews_cli import cli
from supy.data_model.core import SUEWSConfig
from supy.data_model.core.physics_written import respell_options

pytestmark = [pytest.mark.unit, pytest.mark.cfg, pytest.mark.contract("C-VALID")]

_DATA_MODEL_DIR = Path(__file__).resolve().parent
if str(_DATA_MODEL_DIR) not in sys.path:
    sys.path.insert(0, str(_DATA_MODEL_DIR))
build_anchor_dict = import_module("_physics_anchors").build_anchor_dict

OMIT = object()


@pytest.fixture(scope="module")
def ehc_anchor():
    return build_anchor_dict("spartacus_ehc_stebbs")


def _with_facet_value(anchor, facet, idx, value, physics=None):
    """Copy *anchor*, update *physics*, then set or delete one facet value."""
    data = copy.deepcopy(anchor)
    data["model"]["physics"].update(physics or {})
    respell_options(data)
    layer = data["sites"][0]["properties"]["vertical_layers"][facet][idx]
    if value is OMIT:
        layer.pop("soil_store_capacity")
    else:
        layer["soil_store_capacity"] = value
    return data


@pytest.mark.parametrize("facet", ["roofs", "walls"])
@pytest.mark.parametrize("idx", [0, 2])
@pytest.mark.parametrize(
    ("value", "detail"),
    [
        (OMIT, "is missing"),
        (None, "is missing"),
        ({"value": None}, "is missing"),
        ({"value": float("nan")}, r"\(nan\) is not a finite number"),
    ],
    ids=["omitted", "bare-null", "wrapped-null", "nan"],
)
def test_facet_soil_store_capacity_required_when_ehc_resolves_facets(
    ehc_anchor, facet, idx, value, detail
):
    """A missing or non-finite value is refused under EHC with SPARTACUS."""
    data = _with_facet_value(ehc_anchor, facet, idx, value)

    with pytest.raises(ValueError) as excinfo:
        SUEWSConfig.from_dict(data)

    message = str(excinfo.value)
    assert f"vertical_layers.{facet}[{idx}].soil_store_capacity" in message
    assert "EHC resolves the roof and wall facets" in message
    assert re.search(rf"{facet}\[{idx}\]\.soil_store_capacity {detail}", message), (
        message
    )


@pytest.mark.parametrize(
    "physics",
    [
        {"net_radiation": {"narp": {"ldown": "air"}}},
        {"storage_heat": {"value": "stebbs"}},
    ],
    ids=["ehc-with-narp", "stebbs-with-spartacus"],
)
@pytest.mark.parametrize("value", [OMIT, None], ids=["omitted", "null"])
def test_facet_soil_store_capacity_not_required_when_facets_unresolved(
    ehc_anchor, physics, value
):
    """Where the bridge does not read the field, omission and null stay accepted."""
    data = _with_facet_value(ehc_anchor, "walls", 1, value, physics=physics)

    cfg = SUEWSConfig.from_dict(data)

    assert cfg.sites[0].properties.vertical_layers.walls[1].soil_store_capacity is None


def test_facet_soil_store_capacity_rejected_from_yaml(ehc_anchor, tmp_path):
    """The same refusal reaches ``SUEWSConfig.from_yaml``."""
    path = tmp_path / "facet_soil.yml"
    path.write_text(
        yaml.safe_dump(_with_facet_value(ehc_anchor, "roofs", 1, OMIT)),
        encoding="utf-8",
    )

    with pytest.raises(ValueError, match=r"roofs\[1\]\.soil_store_capacity is missing"):
        SUEWSConfig.from_yaml(str(path))


def test_live_edit_rejected_by_engine_handoff(ehc_anchor):
    """A value removed after loading is refused at ``validate_for_engine``."""
    cfg = SUEWSConfig.from_dict(copy.deepcopy(ehc_anchor))
    cfg.sites[0].properties.vertical_layers.roofs[0].soil_store_capacity = None

    with pytest.raises(ValueError, match=r"roofs\[0\]\.soil_store_capacity is missing"):
        cfg.validate_for_engine()


def test_suews_validate_reports_missing_facet_soil_store_capacity(ehc_anchor, tmp_path):
    """``suews validate`` exits 1 and names the field instead of passing it to the run."""
    data = _with_facet_value(ehc_anchor, "walls", 1, OMIT)
    path = tmp_path / "facet_soil.yml"
    path.write_text(yaml.safe_dump(data, sort_keys=False), encoding="utf-8")

    result = CliRunner().invoke(
        cli,
        [
            "validate",
            str(path),
            "--mode",
            "dev",
            "--forcing",
            "off",
            "--format",
            "json",
        ],
        terminal_width=220,
    )

    assert result.exit_code == 1, result.output
    assert "walls[1].soil_store_capacity is missing" in result.output
