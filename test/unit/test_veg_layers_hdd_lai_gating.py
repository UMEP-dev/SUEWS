"""Vegetation layer lists, the ``hdd_id`` state and wrapped-null LAI thresholds.

gh#2309 Wave E3, three gaps:

- under SPARTACUS (``net_radiation > 1000``), the one reader of
  ``vertical_layers.veg_frac``, ``veg_scale`` and ``veg_ext``, an omitted entry
  shortened the list; the configuration loaded and only the engine bridge,
  which needs ``nlayer`` entries, refused it. It is now refused at load and at
  the engine handoff; where SPARTACUS is off the lists are not read and a short
  list is still accepted (gh#2363);
- ``initial_states.hdd_id`` given as a list shorter than twelve was replaced by
  the defaults, so every slot started from zero. It is now refused with its
  path;
- ``{value: null}`` on ``lai.base_temperature`` or ``lai.lai_max`` raised a
  raw ``TypeError`` in the LAI range check, reported
  as "suspected schema drift" with no field path. The range check now skips a
  value it cannot compare, so the active-scheme checks report the field; under
  observed LAI the GDD thresholds are not read and the null is accepted.

Each case perturbs one of the physics anchors used by the adversarial mutation
harness through ``SUEWSConfig.from_dict``; one case per family also goes
through ``from_yaml``, and the vegetation lists through a live edit checked at
the engine handoff and the ``df_state`` export.
"""

import copy
from importlib import import_module
from pathlib import Path
import re
import sys

import pytest
import yaml

from supy import SUEWSSimulation, validate_config
from supy.data_model.core import SUEWSConfig
from supy.data_model.core.provenance import capture_provenance_from_model

pytestmark = [pytest.mark.unit, pytest.mark.cfg, pytest.mark.contract("C-VALID")]

_DATA_MODEL_DIR = Path(__file__).resolve().parent
if str(_DATA_MODEL_DIR) not in sys.path:
    sys.path.insert(0, str(_DATA_MODEL_DIR))
_anchors_module = import_module("_physics_anchors")
build_anchor_dict = _anchors_module.build_anchor_dict
ANCHOR_NAMES = _anchors_module.ANCHOR_NAMES

SPARTACUS = "spartacus_ehc_stebbs"
BASELINE = "all_surfaces_baseline"
OBSERVED = "observed_and_dyohm"
MODELLED_LAI = [name for name in ANCHOR_NAMES if name != OBSERVED]
VEG_LISTS = ("veg_frac", "veg_scale", "veg_ext")
VEGETATED = ("evetr", "dectr", "grass")
HDD_SLOTS = 12


@pytest.fixture(scope="module")
def anchors():
    return {name: build_anchor_dict(name) for name in ANCHOR_NAMES}


def _vertical_layers(data):
    return data["sites"][0]["properties"]["vertical_layers"]


def _list_values(raw):
    return list(raw["value"] if isinstance(raw, dict) else raw)


def _with_veg_list(anchors, anchor, field_name, length, physics=None):
    """Copy *anchor*, update *physics* and resize one vegetation list."""
    data = copy.deepcopy(anchors[anchor])
    data["model"]["physics"].update(physics or {})
    layers = _vertical_layers(data)
    values = _list_values(layers[field_name])
    values = (values * 2)[:length] if length > len(values) else values[:length]
    layers[field_name] = {"value": values}
    return data


def _veg_error(field_name, got):
    return re.escape(f"vertical_layers.{field_name} has {got} values")


def _with_hdd_list(anchors, anchor, values):
    data = copy.deepcopy(anchors[anchor])
    data["sites"][0]["initial_states"]["hdd_id"] = values
    return data


def _with_lai(anchors, anchor, surface, field_name, value):
    data = copy.deepcopy(anchors[anchor])
    data["sites"][0]["properties"]["land_cover"][surface]["lai"][field_name] = value
    return data


# --- SPARTACUS vegetation layer lists ----------------------------------------


@pytest.mark.parametrize("field_name", VEG_LISTS)
def test_spartacus_rejects_short_vegetation_list(anchors, field_name):
    nlayer = _vertical_layers(anchors[SPARTACUS])["nlayer"]["value"]
    data = _with_veg_list(anchors, SPARTACUS, field_name, nlayer - 1)
    with pytest.raises(ValueError, match=_veg_error(field_name, nlayer - 1)):
        SUEWSConfig.from_dict(data)


def test_spartacus_accepts_longer_vegetation_list(anchors):
    """The bridge reads the first ``nlayer`` entries of a longer list, as here."""
    nlayer = _vertical_layers(anchors[SPARTACUS])["nlayer"]["value"]
    data = _with_veg_list(anchors, SPARTACUS, "veg_frac", nlayer + 1)
    SUEWSConfig.from_dict(data).validate_for_engine()


@pytest.mark.parametrize(
    ("anchor", "physics"),
    [
        pytest.param(SPARTACUS, {"net_radiation": {"narp": {"ldown": "air"}}}, id="ehc-without-spartacus"),
        pytest.param(BASELINE, None, id="ohm-narp"),
    ],
)
@pytest.mark.parametrize("field_name", VEG_LISTS)
def test_short_vegetation_list_accepted_without_spartacus(
    anchors, anchor, physics, field_name
):
    """Without SPARTACUS nothing reads the vegetation lists (gh#2363)."""
    data = _with_veg_list(anchors, anchor, field_name, 2, physics=physics)
    SUEWSConfig.from_dict(data).validate_for_engine()


def test_vegetation_list_live_edit_rejected_at_handoff_and_export(anchors):
    config = SUEWSConfig.from_dict(copy.deepcopy(anchors[SPARTACUS]))
    layers = config.sites[0].properties.vertical_layers
    layers.veg_ext = [-999.0]
    with pytest.raises(ValueError, match=_veg_error("veg_ext", 1)):
        config.validate_for_engine()
    with pytest.raises(ValueError, match=_veg_error("veg_ext", 1)):
        config.to_df_state()


# --- omitted veg_ext follows nlayer (gh#3190) --------------------------------


def _without_veg_ext(anchors, anchor, count):
    """The anchor cut or extended to *count* layers, with ``veg_ext`` left out."""
    data = copy.deepcopy(anchors[anchor])
    layers = _vertical_layers(data)
    del layers["veg_ext"]
    layers["nlayer"] = {"value": count}
    for name in ("building_frac", "building_scale", "veg_frac", "veg_scale"):
        values = layers[name]["value"]
        layers[name] = {"value": (values + values[-1:] * count)[:count]}
    # The first layer holds all the buildings and trees of the anchor.
    layers["height"] = {"value": [0.0, *(30.0 + 10.0 * i for i in range(count))]}
    for name in ("veg_frac", "veg_scale"):
        layers[name]["value"][1:] = [0.0] * (count - 1)
    for block in (layers, data["sites"][0]["initial_states"]):
        for kind in ("roofs", "walls"):
            if block.get(kind):
                block[kind] = [copy.deepcopy(block[kind][0]) for _ in range(count)]
    return data


def _length_errors(data, field_name):
    report = validate_config(data, mode="dev")
    return [
        issue.message
        for issue in report.errors
        if issue.rule_id == "vertical_layer_dimensions" and field_name in issue.message
    ]


@pytest.mark.parametrize("anchor", [SPARTACUS, BASELINE])
@pytest.mark.parametrize("count", [1, 2, 3, 4, 15])
def test_omitted_veg_ext_has_one_entry_per_layer(anchors, anchor, count):
    data = _without_veg_ext(anchors, anchor, count)
    assert _length_errors(data, "veg_ext") == []
    config = SUEWSConfig.from_dict(copy.deepcopy(data))
    config.validate_for_engine()
    dumped = config.model_dump()["sites"][0]["properties"]["vertical_layers"]
    assert dumped["veg_ext"] == [-999.0] * count
    provenance = capture_provenance_from_model(config)
    assert not [p for p in provenance.user_set_paths if "veg_ext" in p]
    exported = config.to_df_state()["veg_ext"]
    assert exported.shape[1] == count
    assert (exported == -999.0).all(axis=None)


def test_veg_ext_edited_in_place_is_kept(anchors):
    """A default list edited by element is the user's own, like any other list."""
    config = SUEWSConfig.from_dict(_without_veg_ext(anchors, SPARTACUS, 3))
    properties = config.sites[0].properties
    layers = properties.vertical_layers
    layers.veg_ext[0] = 0.5
    properties.vertical_layers = layers
    expected = [0.5, -999.0, -999.0]
    assert config.to_df_state()["veg_ext"].iloc[0].tolist() == expected
    assert properties.model_dump()["vertical_layers"]["veg_ext"] == expected


@pytest.mark.parametrize("anchor", [SPARTACUS, BASELINE])
@pytest.mark.parametrize(("before", "after"), [(4, 3), (2, 3), (3, 2), (5, 4)])
def test_omitted_veg_ext_follows_a_change_of_nlayer(anchors, anchor, before, after):
    """An update that changes the layers does not have to mention ``veg_ext``."""
    simulation = SUEWSSimulation(_without_veg_ext(anchors, anchor, before))
    site = _without_veg_ext(anchors, anchor, after)["sites"][0]
    simulation.update_config({
        "sites": {
            "properties": {"vertical_layers": site["properties"]["vertical_layers"]},
            "initial_states": {
                kind: site["initial_states"][kind]
                for kind in ("roofs", "walls")
                if kind in site["initial_states"]
            },
        }
    })
    simulation.config.validate_for_engine()
    exported = simulation.config.to_df_state()["veg_ext"]
    assert exported.iloc[0].tolist() == [-999.0] * after


@pytest.mark.parametrize("count", [2, 4])
def test_given_veg_ext_of_another_length_is_still_refused(anchors, count):
    data = _without_veg_ext(anchors, SPARTACUS, count)
    _vertical_layers(data)["veg_ext"] = {"value": [-999.0] * 3}
    assert _length_errors(data, "veg_ext")


@pytest.mark.parametrize("field_name", ["veg_frac", "veg_scale"])
def test_other_omitted_vegetation_lists_are_asked_for(anchors, field_name):
    """Only ``veg_ext`` can be left out where SPARTACUS runs and there are trees."""
    data = _without_veg_ext(anchors, SPARTACUS, 4)
    del _vertical_layers(data)[field_name]
    assert _length_errors(data, field_name) == []
    with pytest.raises(ValueError, match=f"{field_name} needs a list of numbers"):
        SUEWSConfig.from_dict(data)


# --- initial_states.hdd_id ---------------------------------------------------


@pytest.mark.parametrize("anchor", ANCHOR_NAMES)
@pytest.mark.parametrize("drop", [0, HDD_SLOTS - 1])
def test_short_hdd_id_list_rejected(anchors, anchor, drop):
    values = [float(i) for i in range(HDD_SLOTS)]
    del values[drop]
    with pytest.raises(
        ValueError, match=re.escape("initial_states.hdd_id has 11 values")
    ):
        SUEWSConfig.from_dict(_with_hdd_list(anchors, anchor, values))


def test_full_hdd_id_list_keeps_every_slot(anchors):
    values = [float(i + 1) for i in range(HDD_SLOTS)]
    config = SUEWSConfig.from_dict(_with_hdd_list(anchors, BASELINE, values))
    assert config.sites[0].initial_states.hdd_id.to_list() == values
    df_state = config.to_df_state()
    assert [df_state["hdd_id", f"({i},)"].iloc[0] for i in range(HDD_SLOTS)] == values


def test_longer_hdd_id_list_reads_first_twelve(anchors):
    """The bridge reads the first twelve of a longer list, as here."""
    values = [float(i + 1) for i in range(HDD_SLOTS + 2)]
    config = SUEWSConfig.from_dict(_with_hdd_list(anchors, BASELINE, values))
    assert config.sites[0].initial_states.hdd_id.to_list() == values[:HDD_SLOTS]


def test_omitted_hdd_id_starts_from_zero(anchors):
    data = copy.deepcopy(anchors[BASELINE])
    data["sites"][0]["initial_states"].pop("hdd_id", None)
    config = SUEWSConfig.from_dict(data)
    assert config.sites[0].initial_states.hdd_id.to_list() == [0.0] * HDD_SLOTS


# --- wrapped-null LAI thresholds ---------------------------------------------


@pytest.mark.parametrize("anchor", MODELLED_LAI)
@pytest.mark.parametrize("field_name", ["base_temperature", "lai_max"])
def test_modelled_lai_wrapped_null_rejected_with_path(anchors, anchor, field_name):
    data = _with_lai(anchors, anchor, "grass", field_name, {"value": None})
    with pytest.raises(ValueError) as excinfo:
        SUEWSConfig.from_dict(data)
    message = str(excinfo.value)
    assert "schema drift" not in message
    assert field_name in message


@pytest.mark.parametrize("anchor", MODELLED_LAI)
@pytest.mark.parametrize("field_name", ["gdd_full", "sdd_full"])
def test_modelled_lai_accepts_wrapped_null_season_total(anchors, anchor, field_name):
    """The fixed growing seasons read neither total (gh#3363)."""
    data = _with_lai(anchors, anchor, "grass", field_name, {"value": None})
    config = SUEWSConfig.from_dict(data)
    config.validate_for_engine()
    assert not config.to_df_state().empty


@pytest.mark.parametrize("surface", VEGETATED)
@pytest.mark.parametrize("field_name", ["base_temperature", "gdd_full"])
def test_observed_lai_accepts_wrapped_null_gdd_threshold(anchors, surface, field_name):
    """Under observed LAI the GDD thresholds are not read (gh#2363)."""
    data = _with_lai(anchors, OBSERVED, surface, field_name, {"value": None})
    config = SUEWSConfig.from_dict(data)
    config.validate_for_engine()
    assert not config.to_df_state().empty


def test_observed_lai_wrapped_null_annotates_without_error(anchors, tmp_path):
    """The annotated-YAML report skips the uncomparable null as the loader does."""
    data = _with_lai(anchors, OBSERVED, "grass", "base_temperature", {"value": None})
    path_yaml = tmp_path / "config.yml"
    path_yaml.write_text(yaml.safe_dump(data), encoding="utf-8")
    config = SUEWSConfig.from_yaml(str(path_yaml))
    annotated = Path(
        config.generate_annotated_yaml(str(path_yaml), str(tmp_path / "out.yml"))
    )
    assert annotated.is_file()


def test_observed_lai_rejects_wrapped_null_lai_max(anchors):
    data = _with_lai(anchors, OBSERVED, "grass", "lai_max", {"value": None})
    with pytest.raises(ValueError) as excinfo:
        SUEWSConfig.from_dict(data)
    assert "schema drift" not in str(excinfo.value)
    assert "lai_max" in str(excinfo.value)


# --- YAML path and unchanged anchors -----------------------------------------


@pytest.mark.parametrize(
    ("data_builder", "fragment"),
    [
        pytest.param(
            lambda a: _with_veg_list(a, SPARTACUS, "veg_scale", 2),
            _veg_error("veg_scale", 2),
            id="spartacus-veg-scale",
        ),
        pytest.param(
            lambda a: _with_hdd_list(a, BASELINE, [0.0] * (HDD_SLOTS - 1)),
            re.escape("initial_states.hdd_id has 11 values"),
            id="hdd-id",
        ),
        pytest.param(
            lambda a: _with_lai(
                a, BASELINE, "dectr", "base_temperature", {"value": None}
            ),
            "base_temperature",
            id="lai-base-temperature",
        ),
    ],
)
def test_from_yaml_rejects(anchors, tmp_path, data_builder, fragment):
    path_yaml = tmp_path / "config.yml"
    path_yaml.write_text(yaml.safe_dump(data_builder(anchors)), encoding="utf-8")
    with pytest.raises(ValueError, match=fragment) as excinfo:
        SUEWSConfig.from_yaml(str(path_yaml))
    assert "schema drift" not in str(excinfo.value)


def test_anchors_still_load(anchors):
    for name in ANCHOR_NAMES:
        SUEWSConfig.from_dict(copy.deepcopy(anchors[name])).validate_for_engine()
