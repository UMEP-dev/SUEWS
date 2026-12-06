"""The Phase A pre-check asks only for fields the schema says the model reads.

Since gh#2686 the pre-check decides whether a field is read from the read
conditions declared on the schema (``read_when``), not from hand-written field
names. Each case below is a change in what the pre-check reports, checked
through the public validator (``validate_config``) with a positive control
beside it, so a test passes only while the gate holds in both directions:

- a biogenic CO2 parameter omitted on a vegetated surface whose fraction is
  zero is not reported; on the same surface with a positive fraction it is;
- a snow parameter omitted while ``snow_use`` is omitted (its default is off)
  is not reported; with ``snow_use`` on it is;
- a roof entry beyond ``nlayer`` is a list-length error only: a field omitted
  there is not reported, while the same field omitted inside ``nlayer`` is.
"""

from __future__ import annotations

import copy

import pytest

from supy._env import trv_supy_module
from supy.data_model.core._yaml_io import safe_load_yaml
from supy.data_model.core.physics_families import flatten_physics_in_config
from supy.data_model.validation.engine import validate_config

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID"),
]

_SAMPLE = trv_supy_module / "sample_data" / "sample_config.yml"
_MISSING_CODES = ("A.MISSING_PARAM", "A.MISSING_PARAM.CRITICAL")


@pytest.fixture(scope="module")
def sample() -> dict:
    mapping = safe_load_yaml(_SAMPLE.read_text(encoding="utf-8"))
    flatten_physics_in_config(mapping)
    return mapping


def _set(node: dict, key: str, value) -> None:
    if isinstance(node.get(key), dict) and "value" in node[key]:
        node[key]["value"] = value
    else:
        node[key] = value


def _properties(mapping: dict) -> dict:
    return mapping["sites"][0]["properties"]


def _report(mapping: dict):
    return validate_config(mapping, mode="dev", science_fixes="off")


def _missing(report) -> set[str]:
    return {
        issue.yaml_path
        for issue in [*report.errors, *report.warnings]
        if issue.code in _MISSING_CODES
    }


@pytest.mark.parametrize(("dectr_sfr", "reported"), [(0.0, False), (0.02, True)])
def test_biogenic_co2_parameter_reported_only_on_a_present_surface(
    sample, dectr_sfr, reported
):
    mapping = copy.deepcopy(sample)
    _set(mapping["model"]["physics"], "emissions", 11)
    land_cover = _properties(mapping)["land_cover"]
    # The sample holds dectr at 0.02: move it to paved so the fractions sum to one.
    _set(land_cover["dectr"], "sfr", dectr_sfr)
    _set(land_cover["paved"], "sfr", 0.45 - dectr_sfr)
    del land_cover["dectr"]["beta_bio_co2"]

    report = _report(mapping)

    path = "sites[0].properties.land_cover.dectr.beta_bio_co2"
    assert (path in _missing(report)) is reported
    if not reported:
        assert report.is_config_runnable, [i.message for i in report.errors]


@pytest.mark.parametrize(("snow_use", "reported"), [(None, False), (1, True)])
def test_snow_parameter_reported_only_with_snow_on(sample, snow_use, reported):
    mapping = copy.deepcopy(sample)
    if snow_use is None:
        del mapping["model"]["physics"]["snow_use"]
    else:
        _set(mapping["model"]["physics"], "snow_use", snow_use)
    del _properties(mapping)["snow"]["snow_density_max"]

    missing = _missing(_report(mapping))

    assert ("sites[0].properties.snow.snow_density_max" in missing) is reported


@pytest.mark.parametrize(("position", "reported"), [(3, False), (0, True)])
def test_roof_field_reported_only_below_nlayer(sample, position, reported):
    mapping = copy.deepcopy(sample)
    physics = mapping["model"]["physics"]
    # SPARTACUS with EHC reads soil_store_capacity on each roof layer.
    _set(physics, "net_radiation", 1003)
    _set(physics, "storage_heat", 5)
    layers = _properties(mapping)["vertical_layers"]
    nlayer = layers["nlayer"]
    assert (nlayer["value"] if isinstance(nlayer, dict) else nlayer) == 3
    roofs = layers["roofs"]
    if position == len(roofs):
        roofs.append(copy.deepcopy(roofs[-1]))
    del roofs[position]["soil_store_capacity"]

    report = _report(mapping)

    path = f"sites[0].properties.vertical_layers.roofs[{position}].soil_store_capacity"
    assert (path in _missing(report)) is reported
    if not reported:
        # The extra entry is refused for its count, not for its content.
        codes = {issue.code for issue in report.errors}
        assert "A.DIMENSION_MISMATCH" in codes
