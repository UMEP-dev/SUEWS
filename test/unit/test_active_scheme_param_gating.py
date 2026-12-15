"""Active schemes reject missing biogenic CO2, LAI-power and OHM parameters.

gh#2309: biogenic CO2 scalars and modelled-LAI power coefficients defaulted to
None, so an omitted or null value dropped out of the engine YAML; the
configuration loaded and was refused only by the engine bridge at run time.
Defaulted companions (OHM thresholds, AnOHM parameters, enhanced biogenic
coefficients) accepted an explicit null that did the same. The gates follow
what the kernel reads and never exceed the bridge's own requirements. Each is now rejected where the
selected scheme reads it, and still accepted where it does not (gh#2363), as
recorded in ``known_mutation_gaps.json``.

Each case perturbs the packaged sample through ``SUEWSConfig.from_dict``; one
case per family also goes through ``from_yaml``, and programmatic construction
is checked at the engine handoff.
"""

import copy

import pytest
import yaml

from supy._env import trv_supy_module
from supy.data_model.core import SUEWSConfig

pytestmark = [pytest.mark.unit, pytest.mark.cfg, pytest.mark.contract("C-VALID")]

LC = "sites.0.properties.land_cover"
OMIT = object()


@pytest.fixture(scope="module")
def sample_dict():
    text = (trv_supy_module / "sample_data" / "sample_config.yml").read_text(
        encoding="utf-8"
    )
    return yaml.safe_load(text)


def _parent_and_key(data, dotted):
    keys = dotted.split(".")
    node = data
    for key in keys[:-1]:
        node = node[int(key)] if isinstance(node, list) else node[key]
    return node, keys[-1]


def _build(sample_dict, physics, path, value, extra=None):
    """Copy the sample, set *physics* options and write *value* at *path*.

    ``value`` is ``OMIT`` to delete the key, ``None`` for ``{value: null}``,
    or a number. *extra* maps further paths to numbers written first.
    """
    data = copy.deepcopy(sample_dict)
    data["model"]["physics"].update(physics)
    for extra_path, extra_value in (extra or {}).items():
        parent, key = _parent_and_key(data, extra_path)
        parent[key] = {"value": extra_value}
    # The sample's CO2 point source is required for every biogenic method.
    data["sites"][0]["properties"]["anthropogenic_emissions"]["co2"][
        "emission_co2_point_source"
    ] = {"value": 0.0}
    parent, key = _parent_and_key(data, path)
    if value is OMIT:
        parent.pop(key)
    else:
        parent[key] = {"value": value}
    return data


EM = "emissions"
SH = "storage_heat"

# (case id, physics, path, error fragment) -- rejected for omit and null.
REJECT_OMIT_OR_NULL = [
    (
        "bio-alpha-rect",
        {EM: {"value": 12}},
        f"{LC}.grass.alpha_bio_co2",
        "land_cover.grass.alpha_bio_co2 is None",
    ),
    (
        "bio-beta-rect",
        {EM: {"value": 12}},
        f"{LC}.dectr.beta_bio_co2",
        "land_cover.dectr.beta_bio_co2 is None",
    ),
    (
        "bio-resp-a-rect",
        {EM: {"value": 12}},
        f"{LC}.dectr.resp_a",
        "land_cover.dectr.resp_a is None",
    ),
    (
        "bio-resp-b-cond",
        {EM: {"value": 42}},
        f"{LC}.grass.resp_b",
        "land_cover.grass.resp_b is None",
    ),
    (
        "bio-theta-local",
        {EM: {"value": 22}},
        f"{LC}.grass.theta_bio_co2",
        "land_cover.grass.theta_bio_co2 is None",
    ),
    (
        "lai-power",
        {},
        f"{LC}.grass.lai.lai_power.growth_gdd",
        "land_cover.grass.lai.lai_power.growth_gdd is None",
    ),
]

# (case id, physics, path, error fragment) -- defaulted: null rejected, omit kept.
REJECT_NULL_ONLY = [
    (
        "bio-enh-general",
        {EM: {"value": 32}},
        # Read from the evergreen surface even though the sample has evetr.sfr 0.
        f"{LC}.evetr.alpha_enh_bioco2",
        "land_cover.evetr.alpha_enh_bioco2 needs a number when emissions method 32",
    ),
    (
        "ohm-threshold-sw",
        {SH: {"value": 1}},
        f"{LC}.bldgs.ohm_threshold_summer_winter",
        "land_cover.bldgs.ohm_threshold_summer_winter needs a number",
    ),
    (
        "ohm-threshold-wd-veg",
        {SH: {"value": 1}},
        f"{LC}.grass.ohm_threshold_wet_dry",
        "land_cover.grass.ohm_threshold_wet_dry needs a number",
    ),
    (
        # Full DyOHM uses ordinary OHM until a full day of means (gh#2810).
        "ohm-threshold-full-dyohm",
        {SH: {"value": 6}},
        f"{LC}.grass.ohm_threshold_summer_winter",
        "land_cover.grass.ohm_threshold_summer_winter needs a number",
    ),
    (
        "anohm-ch",
        {SH: {"value": 3}},
        f"{LC}.paved.ch_anohm",
        "land_cover.paved.ch_anohm needs a number",
    ),
    # The sample has no evergreen trees (evetr.sfr == 0), yet AnOHM loops over
    # 1..nsurf and the Rust bridge requires all three fields regardless of sfr.
    (
        "anohm-ch-zero-sfr",
        {SH: {"value": 3}},
        f"{LC}.evetr.ch_anohm",
        "land_cover.evetr.ch_anohm needs a number",
    ),
    (
        "anohm-k-zero-sfr",
        {SH: {"value": 3}},
        f"{LC}.evetr.k_anohm",
        "land_cover.evetr.k_anohm needs a number",
    ),
    (
        "anohm-rho-cp-zero-sfr",
        {SH: {"value": 3}},
        f"{LC}.evetr.rho_cp_anohm",
        "land_cover.evetr.rho_cp_anohm needs a number",
    ),
]

# (case id, physics, path) -- the selected scheme does not read the field.
ACCEPT_INACTIVE = [
    ("bio-off", {EM: {"value": 2}}, f"{LC}.grass.alpha_bio_co2"),
    # The sample has no evergreen trees (evetr.sfr == 0).
    ("bio-absent-surface", {EM: {"value": 12}}, f"{LC}.evetr.beta_bio_co2"),
    ("bio-theta-rect", {EM: {"value": 12}}, f"{LC}.grass.theta_bio_co2"),
    ("bio-alpha-cond", {EM: {"value": 42}}, f"{LC}.grass.alpha_bio_co2"),
    ("bio-enh-rect", {EM: {"value": 12}}, f"{LC}.evetr.alpha_enh_bioco2"),
    (
        "bio-enh-general-not-evergreen",
        {EM: {"value": 32}},
        f"{LC}.dectr.alpha_enh_bioco2",
    ),
    (
        "lai-power-observed",
        {"leaf_area_index": "observed"},
        f"{LC}.grass.lai.lai_power.growth_gdd",
    ),
    ("ohm-threshold-wd-paved", {SH: {"value": 1}}, f"{LC}.paved.ohm_threshold_wet_dry"),
    ("anohm-under-ohm", {SH: {"value": 1}}, f"{LC}.paved.ch_anohm"),
]


@pytest.mark.parametrize("value", [OMIT, None], ids=["omit", "null"])
@pytest.mark.parametrize(
    ("physics", "path", "fragment"),
    [case[1:] for case in REJECT_OMIT_OR_NULL],
    ids=[case[0] for case in REJECT_OMIT_OR_NULL],
)
def test_active_scheme_rejects_missing_value(
    sample_dict, physics, path, fragment, value
):
    data = _build(sample_dict, physics, path, value)
    with pytest.raises(ValueError, match=fragment):
        SUEWSConfig.from_dict(data)


@pytest.mark.parametrize(
    ("physics", "path", "fragment"),
    [case[1:] for case in REJECT_NULL_ONLY],
    ids=[case[0] for case in REJECT_NULL_ONLY],
)
def test_active_scheme_rejects_null_but_keeps_default(
    sample_dict, physics, path, fragment
):
    with pytest.raises(ValueError, match=fragment):
        SUEWSConfig.from_dict(_build(sample_dict, physics, path, None))

    config = SUEWSConfig.from_dict(_build(sample_dict, physics, path, OMIT))
    node = config
    for step in path.split("."):
        node = node[int(step)] if step.isdigit() else getattr(node, step)
    assert getattr(node, "value", node) is not None


@pytest.mark.parametrize("value", [OMIT, None], ids=["omit", "null"])
@pytest.mark.parametrize(
    ("physics", "path"),
    [case[1:] for case in ACCEPT_INACTIVE],
    ids=[case[0] for case in ACCEPT_INACTIVE],
)
def test_inactive_scheme_accepts_missing_value(sample_dict, physics, path, value):
    config = SUEWSConfig.from_dict(_build(sample_dict, physics, path, value))
    assert isinstance(config, SUEWSConfig)


# (case id, physics, path, extra edits, fragment) -- exactly at the kernel's
# single-precision reading thresholds, so still read and still rejected.
REJECT_AT_THRESHOLD = [
    (
        "resp-surface-at-0.005",
        {EM: {"value": 12}},
        f"{LC}.grass.resp_a",
        {f"{LC}.grass.sfr": 0.005, f"{LC}.paved.sfr": 0.455},
        "land_cover.grass.resp_a is None",
    ),
    (
        "resp-vegetation-sum-at-0.01",
        {EM: {"value": 12}},
        f"{LC}.dectr.resp_b",
        {f"{LC}.dectr.sfr": 0.006, f"{LC}.grass.sfr": 0.004, f"{LC}.paved.sfr": 0.47},
        "land_cover.dectr.resp_b is None",
    ),
]


@pytest.mark.parametrize(
    ("physics", "path", "extra", "fragment"),
    [case[1:] for case in REJECT_AT_THRESHOLD],
    ids=[case[0] for case in REJECT_AT_THRESHOLD],
)
def test_field_at_reading_threshold_is_rejected(
    sample_dict, physics, path, extra, fragment
):
    with pytest.raises(ValueError, match=fragment):
        SUEWSConfig.from_dict(_build(sample_dict, physics, path, OMIT, extra))


# (case id, physics, path, extra edits) -- below the kernel's reading thresholds.
ACCEPT_BELOW_THRESHOLD = [
    (
        "resp-surface-below-0.005",
        {EM: {"value": 12}},
        f"{LC}.grass.resp_a",
        {f"{LC}.grass.sfr": 0.004, f"{LC}.paved.sfr": 0.456},
    ),
    (
        "resp-vegetation-sum-below-0.01",
        {EM: {"value": 12}},
        f"{LC}.dectr.resp_b",
        {f"{LC}.dectr.sfr": 0.006, f"{LC}.grass.sfr": 0.003, f"{LC}.paved.sfr": 0.471},
    ),
    (
        "wet-dry-no-soil-store",
        {SH: {"value": 1}},
        f"{LC}.grass.ohm_threshold_wet_dry",
        {f"{LC}.grass.soil_store_capacity": 0.0},
    ),
]


@pytest.mark.parametrize(
    ("physics", "path", "extra"),
    [case[1:] for case in ACCEPT_BELOW_THRESHOLD],
    ids=[case[0] for case in ACCEPT_BELOW_THRESHOLD],
)
def test_field_below_reading_threshold_accepts_null(sample_dict, physics, path, extra):
    config = SUEWSConfig.from_dict(_build(sample_dict, physics, path, None, extra))
    assert isinstance(config, SUEWSConfig)


def _case_by_id(cases, case_id):
    for item in cases:
        if item[0] == case_id:
            return item[1:]
    raise KeyError(case_id)


@pytest.mark.parametrize(
    ("physics", "path", "fragment"),
    [
        REJECT_OMIT_OR_NULL[0][1:],
        REJECT_OMIT_OR_NULL[5][1:],
        _case_by_id(REJECT_NULL_ONLY, "bio-enh-general"),
        _case_by_id(REJECT_NULL_ONLY, "ohm-threshold-sw"),
        _case_by_id(REJECT_NULL_ONLY, "anohm-ch"),
        _case_by_id(REJECT_NULL_ONLY, "anohm-ch-zero-sfr"),
    ],
    ids=[
        "biogenic",
        "lai-power",
        "biogenic-enh",
        "ohm-threshold",
        "anohm",
        "anohm-zero-sfr",
    ],
)
def test_from_yaml_rejects_and_engine_handoff_catches_programmatic(
    sample_dict, tmp_path, physics, path, fragment
):
    """The YAML route rejects on load; programmatic construction fails at handoff."""
    value = None if "needs a number" in fragment else OMIT
    data = _build(sample_dict, physics, path, value)
    path_yaml = tmp_path / "config.yml"
    path_yaml.write_text(yaml.safe_dump(data, sort_keys=False), encoding="utf-8")
    with pytest.raises(ValueError, match=fragment):
        SUEWSConfig.from_yaml(str(path_yaml))

    config = SUEWSConfig(**data)
    with pytest.raises(ValueError, match=fragment):
        config.validate_for_engine()


def test_sample_configuration_still_loads(sample_dict):
    """The packaged sample supplies every newly required value."""
    for physics in ({EM: {"value": 12}}, {EM: {"value": 34}}, {SH: {"value": 8}}):
        data = copy.deepcopy(sample_dict)
        data["model"]["physics"].update(physics)
        data["sites"][0]["properties"]["anthropogenic_emissions"]["co2"][
            "emission_co2_point_source"
        ] = {"value": 0.0}
        SUEWSConfig.from_dict(data).validate_for_engine()
