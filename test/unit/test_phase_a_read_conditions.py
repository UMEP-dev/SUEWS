"""The Phase A pre-check asks only for fields the schema says the model reads.

Since gh#2686 the pre-check decides whether a field is read from the read
conditions declared on the schema (``read_when``), not from hand-written field
names. Each case below is a change in what the pre-check reports, checked
through the public validator (``validate_config``) with a positive control
beside it, so a test passes only while the gate holds in both directions:

- a biogenic CO2 parameter omitted on a vegetated surface whose fraction is
  zero (also written ``"0.0"``) is not reported; on the same surface with a
  positive fraction it is;
- with STEBBS off, in any spelling the model accepts (``false``, ``0``,
  ``"false"``), its switches are not required;
- a snow parameter omitted while ``snow_use`` is omitted (its default is off)
  is not reported; with ``snow_use`` on it is;
- a roof or wall entry beyond its site's ``nlayer`` is a list-length error
  only: a field omitted there is not reported, while the same field omitted
  inside ``nlayer`` is (two sites with different ``nlayer``).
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


@pytest.mark.parametrize(
    ("dectr_sfr", "reported"), [(0.0, False), ("0.0", False), (0.02, True)]
)
def test_biogenic_co2_parameter_reported_only_on_a_present_surface(
    sample, dectr_sfr, reported
):
    mapping = copy.deepcopy(sample)
    _set(mapping["model"]["physics"], "emissions", 11)
    land_cover = _properties(mapping)["land_cover"]
    # The sample holds dectr at 0.02: move it to paved so the fractions sum to one.
    _set(land_cover["dectr"], "sfr", dectr_sfr)
    _set(land_cover["paved"], "sfr", 0.45 - float(dectr_sfr))
    del land_cover["dectr"]["beta_bio_co2"]

    report = _report(mapping)

    path = "sites[0].properties.land_cover.dectr.beta_bio_co2"
    assert (path in _missing(report)) is reported
    if not reported:
        assert report.is_config_runnable, [i.message for i in report.errors]


@pytest.mark.parametrize("enabled", [False, 0, "false"])
def test_stebbs_switches_not_required_when_stebbs_is_off(sample, enabled):
    """Every spelling the model accepts for STEBBS off is read as off."""
    mapping = copy.deepcopy(sample)
    stebbs = mapping["model"]["physics"]["stebbs"]
    stebbs["enabled"] = enabled
    del stebbs["capacitance"]
    del stebbs["setpoint"]

    report = _report(mapping)

    missing = _missing(report)
    assert "model.physics.stebbs.capacitance" not in missing
    assert "model.physics.stebbs.setpoint" not in missing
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


def _two_sites(sample: dict) -> dict:
    """SPARTACUS with EHC (each roof and wall layer's soil store is read) on two
    sites: the sample (``nlayer`` 3) and a copy cut to ``nlayer`` 2."""
    mapping = copy.deepcopy(sample)
    physics = mapping["model"]["physics"]
    _set(physics, "net_radiation", 1003)
    _set(physics, "storage_heat", 5)
    second = copy.deepcopy(mapping["sites"][0])
    second["name"] = f"{second['name']}_two_layers"
    second["gridiv"] += 1
    layers = second["properties"]["vertical_layers"]
    _set(layers, "nlayer", 2)
    for key, value in layers.items():
        keep = 3 if key == "height" else 2  # height holds nlayer + 1 levels
        if isinstance(value, dict) and isinstance(value.get("value"), list):
            value["value"] = value["value"][:keep]
        elif isinstance(value, list):
            layers[key] = value[:keep]
    for facet in ("roofs", "walls"):
        second["initial_states"][facet] = second["initial_states"][facet][:2]
    mapping["sites"].append(second)
    return mapping


def test_two_site_setting_is_accepted(sample):
    """The setting the layer cases start from is one the model accepts."""
    report = _report(_two_sites(sample))
    assert report.is_config_runnable, [i.message for i in report.errors]


@pytest.mark.parametrize("facet", ["roofs", "walls"])
@pytest.mark.parametrize(("site", "reported"), [(0, True), (1, False)])
def test_layer_field_reported_only_below_its_site_nlayer(sample, facet, site, reported):
    """Index 2 is inside ``nlayer`` 3 on the first site and beyond ``nlayer`` 2 on
    the second, where the entry is added for the test."""
    mapping = _two_sites(sample)
    entries = mapping["sites"][site]["properties"]["vertical_layers"][facet]
    if len(entries) == 2:
        entries.append(copy.deepcopy(entries[-1]))
    del entries[2]["soil_store_capacity"]

    report = _report(mapping)

    facet_path = f"sites[{site}].properties.vertical_layers.{facet}"
    assert (f"{facet_path}[2].soil_store_capacity" in _missing(report)) is reported
    if not reported:
        # The extra entry is refused for its count, at its own list, not for
        # its content.
        dimension = {
            issue.yaml_path
            for issue in report.errors
            if issue.code == "A.DIMENSION_MISMATCH"
        }
        assert dimension == {facet_path}
