"""Thermal layers and initial temperatures where a storage-heat scheme reads them.

gh#2309: where a storage-heat scheme reads a land-cover or facet
``thermal_layers`` array, an omitted entry shortened the list (shifting the
deeper layers up) and a null entry reached the engine YAML; the configuration
loaded and only the run or the ``df_state`` export refused it. An explicit
null on ``initial_states.<surface>.tsfc`` (read under every method), on
``tin`` under EHC with the explicit coupling (gh#3348; with SPARTACUS not that of
``bldgs``), and on the roof and wall ``tsfc``/``tin`` where SPARTACUS and that
coupling read them (gh#3284) dropped the key, so the model ran from another value.
Each is now refused where the scheme reads it and still accepted where it does not
(gh#2363).

Each case perturbs one of the physics anchors used by the adversarial mutation
harness through ``SUEWSConfig.from_dict``; one case per family also goes
through ``from_yaml``, and the initial-temperature check through a live edit
checked at the engine handoff.
"""

import copy
from importlib import import_module
from pathlib import Path
import re
import sys

import pytest
import yaml

from supy.data_model.core import SUEWSConfig
from supy.data_model.core.site import Conductance
from supy.data_model.core.state import (
    InitialStateBldgs,
    InitialStateBsoil,
    InitialStateDectr,
    InitialStateEvetr,
    InitialStateGrass,
    InitialStatePaved,
    InitialStateVeg,
    InitialStateWater,
    RoofInitialState,
    SurfaceInitialState,
)
from supy.data_model.core.physics_written import respell_options

pytestmark = [pytest.mark.unit, pytest.mark.cfg, pytest.mark.contract("C-VALID")]

_DATA_MODEL_DIR = Path(__file__).resolve().parent
if str(_DATA_MODEL_DIR) not in sys.path:
    sys.path.insert(0, str(_DATA_MODEL_DIR))
build_anchor_dict = import_module("_physics_anchors").build_anchor_dict

LC = "sites.0.properties.land_cover"
VL = "sites.0.properties.vertical_layers"
INIT = "sites.0.initial_states"
OMIT = object()

BASELINE = "all_surfaces_baseline"
EHC = "spartacus_ehc_stebbs"
EHC_EXPLICIT = "spartacus_ehc_stebbs_explicit"
DYOHM = "observed_and_dyohm"


@pytest.fixture(scope="module")
def anchors():
    built = {name: build_anchor_dict(name) for name in (BASELINE, EHC, DYOHM)}
    explicit = copy.deepcopy(built[EHC])
    explicit["model"]["physics"]["ehc_surface_coupling"] = "explicit"
    return {**built, EHC_EXPLICIT: explicit}


def _node(data, dotted):
    node = data
    for key in dotted.split("."):
        node = node[int(key)] if isinstance(node, list) else node[key]
    return node


def _edit_layer(anchors, anchor, array_path, idx, value):
    """Copy *anchor* and delete (``OMIT``) or null entry *idx* of a layer array."""
    data = copy.deepcopy(anchors[anchor])
    parent_path, key = array_path.rsplit(".", 1)
    parent = _node(data, parent_path)
    raw = parent[key]
    values = list(raw["value"] if isinstance(raw, dict) else raw)
    if value is OMIT:
        del values[idx]
    else:
        values[idx] = value
    parent[key] = {"value": values}
    return data


def _edit_scalar(anchors, anchor, path, value, physics=None):
    """Copy *anchor*, update *physics*, then delete (``OMIT``) or null *path*."""
    data = copy.deepcopy(anchors[anchor])
    data["model"]["physics"].update(physics or {})
    respell_options(data)
    parent_path, key = path.rsplit(".", 1)
    parent = _node(data, parent_path)
    if value is OMIT:
        parent.pop(key)
    else:
        parent[key] = {"value": None}
    return data


def _length_error(label):
    return re.escape(f"{label} must be a list of 5 numbers")


def _entry_error(label, idx):
    return re.escape(f"{label}[{idx}] (None) must be a finite number")


# (case id, anchor, array path, index) -- an omitted entry is refused.
REJECT_OMITTED_ENTRY = [
    ("ehc-paved-k", EHC, f"{LC}.paved.thermal_layers.k", 2),
    ("ehc-roof-dz", EHC, f"{VL}.roofs.0.thermal_layers.dz", 1),
    ("dyohm-bldgs-dz", DYOHM, f"{LC}.bldgs.thermal_layers.dz", 3),
    ("dyohm-grass-k-first", DYOHM, f"{LC}.grass.thermal_layers.k", 0),
    ("dyohm-grass-k-deeper", DYOHM, f"{LC}.grass.thermal_layers.k", 4),
    ("ohm-paved-rho-cp-first", BASELINE, f"{LC}.paved.thermal_layers.rho_cp", 0),
    ("ohm-paved-k-deeper", BASELINE, f"{LC}.paved.thermal_layers.k", 2),
]

# (case id, anchor, array path, label, index) -- a null entry is refused.
REJECT_NULL_ENTRY = [
    (
        "ehc-paved-k-deeper",
        EHC,
        f"{LC}.paved.thermal_layers.k",
        "land_cover.paved.thermal_layers.k",
        3,
    ),
    (
        "ehc-wall-rho-cp",
        EHC,
        f"{VL}.walls.1.thermal_layers.rho_cp",
        "vertical_layers.walls[1].thermal_layers.rho_cp",
        4,
    ),
    (
        "dyohm-grass-dz-first",
        DYOHM,
        f"{LC}.grass.thermal_layers.dz",
        "land_cover.grass.thermal_layers.dz",
        0,
    ),
    (
        "ohm-paved-k-first",
        BASELINE,
        f"{LC}.paved.thermal_layers.k",
        "land_cover.paved.thermal_layers.k",
        0,
    ),
]

# (case id, anchor, array path, index, value) -- not read, so still accepted.
ACCEPT_UNREAD_ENTRY = [
    ("ohm-paved-k-deeper-null", BASELINE, f"{LC}.paved.thermal_layers.k", 2, None),
    ("ohm-paved-dz-omit", BASELINE, f"{LC}.paved.thermal_layers.dz", 2, OMIT),
    ("ohm-roof-k-omit", BASELINE, f"{VL}.roofs.0.thermal_layers.k", 0, OMIT),
    ("dyohm-grass-k-deeper-null", DYOHM, f"{LC}.grass.thermal_layers.k", 3, None),
    ("dyohm-roof-dz-omit", DYOHM, f"{VL}.roofs.0.thermal_layers.dz", 1, OMIT),
]

# (case id, anchor, path, label) -- an explicit null is refused, omission keeps
# the default. Land-cover tsfc is non-Optional at the model schema level;
# tin and facet tsfc remain Optional and are gated by ehc_facet_inputs_present.
REJECT_NULL_INIT = [
    ("ohm-paved-tsfc", BASELINE, f"{INIT}.paved.tsfc", "initial_states.paved.tsfc"),
    ("dyohm-water-tsfc", DYOHM, f"{INIT}.water.tsfc", "initial_states.water.tsfc"),
    (
        "ehc-explicit-paved-tin",
        EHC_EXPLICIT,
        f"{INIT}.paved.tin",
        "initial_states.paved.tin",
    ),
    ("ehc-roof-tsfc", EHC, f"{INIT}.roofs.0.tsfc", "initial_states.roofs[0].tsfc"),
    (
        "ehc-explicit-wall-tin",
        EHC_EXPLICIT,
        f"{INIT}.walls.2.tin",
        "initial_states.walls[2].tin",
    ),
]

# (case id, anchor, path) -- an explicit null is accepted where nothing reads it.
ACCEPT_NULL_INIT = [
    ("ohm-paved-tin", BASELINE, f"{INIT}.paved.tin"),
    ("ohm-roof-tsfc", BASELINE, f"{INIT}.roofs.0.tsfc"),
    ("dyohm-grass-tin", DYOHM, f"{INIT}.grass.tin"),
    ("dyohm-wall-tin", DYOHM, f"{INIT}.walls.0.tin"),
    # The implicit coupling uses the ground and indoor temperatures instead.
    ("ehc-implicit-wall-tin", EHC, f"{INIT}.walls.2.tin"),
    ("ehc-implicit-paved-tin", EHC, f"{INIT}.paved.tin"),
    # With SPARTACUS the roofs and walls stand for the buildings.
    ("ehc-explicit-bldgs-tin", EHC_EXPLICIT, f"{INIT}.bldgs.tin"),
]


@pytest.mark.parametrize(
    ("anchor", "array_path", "idx"),
    [case[1:] for case in REJECT_OMITTED_ENTRY],
    ids=[case[0] for case in REJECT_OMITTED_ENTRY],
)
def test_read_layer_array_rejects_omitted_entry(anchors, anchor, array_path, idx):
    label = array_path.split(".", 3)[-1]
    label = re.sub(r"\.(\d+)\.", r"[\1].", label)
    with pytest.raises(ValueError, match=_length_error(label)):
        SUEWSConfig.from_dict(_edit_layer(anchors, anchor, array_path, idx, OMIT))


@pytest.mark.parametrize(
    ("anchor", "array_path", "label", "idx"),
    [case[1:] for case in REJECT_NULL_ENTRY],
    ids=[case[0] for case in REJECT_NULL_ENTRY],
)
def test_read_layer_entry_rejects_null(anchors, anchor, array_path, label, idx):
    with pytest.raises(ValueError, match=_entry_error(label, idx)):
        SUEWSConfig.from_dict(_edit_layer(anchors, anchor, array_path, idx, None))


@pytest.mark.parametrize(
    ("anchor", "array_path", "idx", "value"),
    [case[1:] for case in ACCEPT_UNREAD_ENTRY],
    ids=[case[0] for case in ACCEPT_UNREAD_ENTRY],
)
def test_unread_layer_entry_accepted(anchors, anchor, array_path, idx, value):
    data = _edit_layer(anchors, anchor, array_path, idx, value)
    assert isinstance(SUEWSConfig.from_dict(data), SUEWSConfig)


def test_ohm_accepts_omitted_diagnostic_arrays(anchors):
    """Under OHM the diagnostic reads ``k`` and ``rho_cp`` only when given."""
    data = copy.deepcopy(anchors[BASELINE])
    layers = _node(data, f"{LC}.paved.thermal_layers")
    layers.pop("k")
    layers.pop("rho_cp")
    assert isinstance(SUEWSConfig.from_dict(data), SUEWSConfig)


def test_dyohm_rejects_omitted_array_outside_the_buildings(anchors):
    """The run stops on it, so loading refuses it (gh#3093)."""
    data = copy.deepcopy(anchors[DYOHM])
    _node(data, f"{LC}.grass.thermal_layers").pop("k")
    with pytest.raises(
        ValueError, match=re.escape("land_cover.grass.thermal_layers.k is missing")
    ):
        SUEWSConfig.from_dict(data)


def test_ehc_rejects_omitted_array(anchors):
    data = copy.deepcopy(anchors[EHC])
    _node(data, f"{LC}.evetr.thermal_layers").pop("dz")
    with pytest.raises(
        ValueError, match=re.escape("land_cover.evetr.thermal_layers.dz is missing")
    ):
        SUEWSConfig.from_dict(data)


@pytest.mark.parametrize(
    ("anchor", "path", "label"),
    [case[1:] for case in REJECT_NULL_INIT],
    ids=[case[0] for case in REJECT_NULL_INIT],
)
def test_read_initial_temperature_rejects_null(anchors, anchor, path, label):
    pattern = (
        re.escape(label)
        if label.endswith(".tsfc") and "[" not in label
        else re.escape(f"{label} needs a number when")
    )
    with pytest.raises(ValueError, match=pattern):
        SUEWSConfig.from_dict(_edit_scalar(anchors, anchor, path, None))

    config = SUEWSConfig.from_dict(_edit_scalar(anchors, anchor, path, OMIT))
    node = config
    for step in path.split("."):
        node = node[int(step)] if step.isdigit() else getattr(node, step)
    assert getattr(node, "value", node) is not None


@pytest.mark.parametrize(
    ("anchor", "path"),
    [case[1:] for case in ACCEPT_NULL_INIT],
    ids=[case[0] for case in ACCEPT_NULL_INIT],
)
def test_unread_initial_temperature_accepts_null(anchors, anchor, path):
    data = _edit_scalar(anchors, anchor, path, None)
    assert isinstance(SUEWSConfig.from_dict(data), SUEWSConfig)


@pytest.mark.parametrize(
    ("data_builder", "fragment"),
    [
        (
            lambda a: _edit_layer(a, EHC, f"{LC}.paved.thermal_layers.k", 2, OMIT),
            _length_error("land_cover.paved.thermal_layers.k"),
        ),
        (
            lambda a: _edit_scalar(a, BASELINE, f"{INIT}.paved.tsfc", None),
            re.escape("initial_states.paved.tsfc"),
        ),
    ],
    ids=["layer-array", "initial-tsfc"],
)
def test_from_yaml_rejects(anchors, tmp_path, data_builder, fragment):
    path_yaml = tmp_path / "config.yml"
    path_yaml.write_text(
        yaml.safe_dump(data_builder(anchors), sort_keys=False), encoding="utf-8"
    )
    with pytest.raises(ValueError, match=fragment):
        SUEWSConfig.from_yaml(str(path_yaml))


def test_live_edit_rejected_by_engine_handoff(anchors):
    """Nulling a read initial temperature after construction cannot reach the engine."""
    config = SUEWSConfig.from_dict(copy.deepcopy(anchors[BASELINE]))
    with pytest.raises(ValueError, match="tsfc"):
        config.sites[0].initial_states.paved.tsfc = None

    # Defence-in-depth: even bypassing validate_assignment is caught at handoff.
    object.__setattr__(  # ruff: ignore[unnecessary-dunder-call]
        config.sites[0].initial_states.paved, "tsfc", None
    )
    with pytest.raises(ValueError, match=re.escape("initial_states.paved.tsfc")):
        config.validate_for_engine()

    config_ehc = SUEWSConfig.from_dict(copy.deepcopy(anchors[EHC_EXPLICIT]))
    with pytest.raises(ValueError, match=re.escape("initial_states.paved.tin")):
        config_ehc.sites[0].initial_states.paved.tin = None
        config_ehc.validate_for_engine()


def test_conductance_ref_defaults_to_none_and_land_cover_tsfc_is_non_optional():
    """Conductance.ref defaults to None and land-cover InitialState*.tsfc rejects null."""
    assert Conductance().ref is None
    assert RoofInitialState(tsfc=None).tsfc is None
    for state_cls in (
        SurfaceInitialState,
        InitialStatePaved,
        InitialStateBldgs,
        InitialStateVeg,
        InitialStateEvetr,
        InitialStateDectr,
        InitialStateGrass,
        InitialStateBsoil,
        InitialStateWater,
    ):
        assert state_cls().tsfc == pytest.approx(15.0)
        for bad in (None, {"value": None}):
            with pytest.raises(ValueError):
                state_cls(tsfc=bad)


def test_anchors_still_load(anchors):
    """Every anchor supplies the newly checked values."""
    for name in (BASELINE, EHC, DYOHM):
        SUEWSConfig.from_dict(copy.deepcopy(anchors[name])).validate_for_engine()
