"""The data model emits the STEBBS values the Rust bridge used to fill in.

gh#2001 (part of gh#1991): ``building_archetype.hhs0`` and the five ``age_*``
occupant fractions sit in the kernel's archetype type but no physics reads them;
they are emitted with zero defaults, the value the bridge's struct started from.

They are internal: a clean export does not show them to users.
"""

import copy

import pytest
import yaml

from supy._env import trv_supy_module
from supy.data_model.core import SUEWSConfig

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-EMIT", "C-ROUNDTRIP"),
]

OCCUPANCY_FIELDS = (
    "hhs0",
    "age_0_4",
    "age_5_11",
    "age_12_18",
    "age_19_64",
    "age_65plus",
)


@pytest.fixture(scope="module")
def sample_dict():
    text = (trv_supy_module / "sample_data" / "sample_config.yml").read_text(
        encoding="utf-8"
    )
    return yaml.safe_load(text)


def _unwrap(value):
    return value["value"] if isinstance(value, dict) else value


def _site_dump(data):
    """Dump the first site exactly as supy hands it to the bridge."""
    config = SUEWSConfig.from_dict(data)
    return config.model_dump(exclude_none=True, mode="json")["sites"][0]


@pytest.mark.parametrize("field", OCCUPANCY_FIELDS)
def test_occupancy_descriptors_are_emitted_as_zero(sample_dict, field):
    dumped = _site_dump(copy.deepcopy(sample_dict))["properties"]["building_archetype"]
    assert _unwrap(dumped[field]) == 0.0


def test_new_keys_stay_out_of_user_export(sample_dict, tmp_path):
    path_out = tmp_path / "clean.yml"
    SUEWSConfig(**copy.deepcopy(sample_dict)).to_yaml(
        str(path_out), include_internal=False
    )
    props = yaml.safe_load(path_out.read_text(encoding="utf-8"))["sites"][0][
        "properties"
    ]
    for field in OCCUPANCY_FIELDS:
        assert field not in props["building_archetype"]
