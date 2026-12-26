"""Land-cover OHM coefficients and anthropogenic CO2 scalars where schemes read them.

gh#2309: the land-cover OHM coefficients ``a1``-``a3`` and the eight
anthropogenic CO2 scalars default to None, so an omitted or null value fell
out of the engine YAML; the configuration loaded and only the engine bridge
refused the run. Where the selected method reads them (storage heat 1, 3, 6, 7
and 8 for the coefficients, on each surface with an area; DyOHM 6 and 7 read them
until a full day of running means, gh#2810; for the scalars, the heat
metabolism bounds under every emissions method except 0, the vehicle energy
factor under the CO2 and statistical heat methods, and the other five under
the CO2 methods), an explicit null is now refused when the configuration loads and an omission at
the engine handoff (``validate_for_engine``), which every run and engine export
passes through. Omission is not refused at load, so older sparse
configurations that the schema migrations carry forward still load. Where the
method does not read them, both are still accepted (gh#2363).

Each case perturbs one of the physics anchors used by the adversarial mutation
harness through ``SUEWSConfig.from_dict``; one case per family also goes
through ``from_yaml``, and one through a live edit checked at the handoff.
The ``df_state`` export refuses such an omission too, on sites that declared
the owning block, so ``SUEWSSimulation`` built from a
path, a mapping or a loaded configuration refuses it alike.
"""

import copy
from importlib import import_module
from pathlib import Path
import re
import sys

import pandas as pd
import pytest
import yaml

from supy import SUEWSSimulation
from supy.data_model.core import SUEWSConfig
from supy.data_model.core.type import resolve_site_air_temperature_fields
from supy.data_model.validation import validate_config
from supy.data_model.validation.pipeline.patches import (
    plan_model_dependent_nullification_patches,
)
from supy.data_model.validation.read_conditions import compile_activation_graph
from supy.data_model.core.physics_written import respell_options

pytestmark = [pytest.mark.unit, pytest.mark.cfg, pytest.mark.contract("C-VALID")]

_DATA_MODEL_DIR = Path(__file__).resolve().parent
if str(_DATA_MODEL_DIR) not in sys.path:
    sys.path.insert(0, str(_DATA_MODEL_DIR))
build_anchor_dict = import_module("_physics_anchors").build_anchor_dict

LC = "sites.0.properties.land_cover"
CO2 = "sites.0.properties.anthropogenic_emissions.co2"
OMIT = object()
BARE_NULL = object()

BASELINE = "all_surfaces_baseline"
CO2_ANCHOR = "co2_methods"
EHC = "spartacus_ehc_stebbs"
DYOHM = "observed_and_dyohm"

CO2_ONLY = (
    "emission_factor_co2_fuel",
    "fraction_fossil_fuel_heating",
    "fraction_fossil_fuel_non_heating",
    "emission_co2_metabolism_max",
    "emission_co2_metabolism_min",
)
VEHICLE = "emission_factor_energy_vehicle"
HEAT_METAB = ("emission_heat_metabolism_max", "emission_heat_metabolism_min")
CO2_SCALARS = (*CO2_ONLY, VEHICLE, *HEAT_METAB)
DETAILED = {"emissions": {"heat": "L11", "co2": {"anthropogenic": "detailed"}}}
OHM_CASES = (
    ("paved", "summer_dry", "a1"),
    ("bldgs", "summer_wet", "a2"),
    ("water", "winter_wet", "a3"),
)


@pytest.fixture(scope="module")
def anchors():
    return {
        name: build_anchor_dict(name) for name in (BASELINE, CO2_ANCHOR, EHC, DYOHM)
    }


def _node(data, dotted):
    node = data
    for key in dotted.split("."):
        node = node[int(key)] if isinstance(node, list) else node[key]
    return node


def _edit(anchors, anchor, path, value, physics=None):
    """Copy *anchor*, update *physics*, then omit, bare-null or wrap-null *path*."""
    data = copy.deepcopy(anchors[anchor])
    data["model"]["physics"].update(physics or {})
    respell_options(data)
    parent_path, key = path.rsplit(".", 1)
    parent = _node(data, parent_path)
    if value is OMIT:
        parent.pop(key)
    elif value is BARE_NULL:
        parent[key] = None
    else:
        parent[key] = {"value": None}
    return data


def _ohm_path(surface, season, term):
    return f"{LC}.{surface}.ohm_coef.{season}.{term}"


def _ohm_label(surface, season, term):
    return re.escape(f"land_cover.{surface}.ohm_coef.{season}.{term} needs a number")


def _co2_label(field):
    return re.escape(f"anthropogenic_emissions.co2.{field} needs a number")


# --- OHM coefficients -------------------------------------------------------


# 3 (AnOHM) is refused outright since its retirement (gh#2907).
@pytest.mark.parametrize("storage_heat", [1, 8])
@pytest.mark.parametrize(("surface", "season", "term"), OHM_CASES)
@pytest.mark.parametrize("null", [None, BARE_NULL], ids=["wrapped", "bare"])
def test_read_ohm_coef_rejects_null_at_load(
    anchors, storage_heat, surface, season, term, null
):
    data = _edit(
        anchors,
        BASELINE,
        _ohm_path(surface, season, term),
        null,
        {"storage_heat": {"value": storage_heat}},
    )
    with pytest.raises(ValueError, match=_ohm_label(surface, season, term)):
        SUEWSConfig.from_dict(data)


@pytest.mark.parametrize("storage_heat", [1])
@pytest.mark.parametrize(("surface", "season", "term"), OHM_CASES)
def test_read_ohm_coef_omission_loads_but_engine_handoff_rejects(
    anchors, storage_heat, surface, season, term
):
    """Older sparse configurations still load; the run is refused before the engine."""
    config = SUEWSConfig.from_dict(
        _edit(
            anchors,
            BASELINE,
            _ohm_path(surface, season, term),
            OMIT,
            {"storage_heat": {"value": storage_heat}},
        )
    )
    with pytest.raises(ValueError, match=_ohm_label(surface, season, term)):
        config.validate_for_engine()


def test_omitted_ohm_coef_block_rejected_at_engine_handoff(anchors):
    """An omitted block is reported once, with the values it must give."""
    config = SUEWSConfig.from_dict(
        _edit(anchors, BASELINE, f"{LC}.paved.ohm_coef", OMIT)
    )
    with pytest.raises(ValueError) as excinfo:
        config.validate_for_engine()
    assert str(excinfo.value).count("land_cover.paved.ohm_coef") == 1
    for season in ("summer_dry", "summer_wet", "winter_dry", "winter_wet"):
        assert f"{season}.a1 to a3" in str(excinfo.value)


DYOHM_CASES = [(DYOHM, 6), (EHC, 7)]
DYOHM_IDS = ["dyohm", "dyohm-stebbs"]


@pytest.mark.parametrize(("anchor", "storage_heat"), DYOHM_CASES, ids=DYOHM_IDS)
@pytest.mark.parametrize("null", [None, BARE_NULL], ids=["wrapped", "bare"])
def test_dyohm_rejects_null_ohm_coef_at_load(anchors, anchor, storage_heat, null):
    """DyOHM uses the coefficients until a full day of means (gh#2810)."""
    data = _edit(
        anchors,
        anchor,
        _ohm_path("paved", "summer_dry", "a1"),
        null,
        {"storage_heat": {"value": storage_heat}},
    )
    with pytest.raises(ValueError, match=_ohm_label("paved", "summer_dry", "a1")):
        SUEWSConfig.from_dict(data)


@pytest.mark.parametrize(("anchor", "storage_heat"), DYOHM_CASES, ids=DYOHM_IDS)
def test_dyohm_omitted_ohm_coef_rejected_at_engine_handoff(
    anchors, anchor, storage_heat
):
    """An omitted coefficient would leave DyOHM with zero storage on day 1."""
    config = SUEWSConfig.from_dict(
        _edit(
            anchors,
            anchor,
            _ohm_path("paved", "summer_dry", "a1"),
            OMIT,
            {"storage_heat": {"value": storage_heat}},
        )
    )
    with pytest.raises(ValueError, match=_ohm_label("paved", "summer_dry", "a1")):
        config.validate_for_engine()


@pytest.mark.parametrize(
    ("anchor", "storage_heat"),
    [(BASELINE, 0), (EHC, 5)],
    ids=["observed", "ehc"],
)
@pytest.mark.parametrize(
    "value", [OMIT, None, BARE_NULL], ids=["omit", "wrapped", "bare"]
)
def test_unread_ohm_coef_accepted(anchors, anchor, storage_heat, value):
    """Storage heat 0 and 5 do not read the land-cover coefficients."""
    data = _edit(
        anchors,
        anchor,
        _ohm_path("paved", "summer_dry", "a1"),
        value,
        {"storage_heat": {"value": storage_heat}},
    )
    SUEWSConfig.from_dict(data).validate_for_engine()


@pytest.mark.parametrize(
    "path",
    [
        _ohm_path("bldgs", "summer_dry", "a1"),
        f"{LC}.bldgs.ohm_threshold_summer_winter",
    ],
    ids=["ohm_coef", "threshold"],
)
@pytest.mark.parametrize(
    "value", [OMIT, None, BARE_NULL], ids=["omit", "wrapped", "bare"]
)
def test_stebbs_building_ohm_inputs_accepted(anchors, path, value):
    """Under 7 STEBBS supplies the building QS, so its OHM row is never read."""
    data = _edit(anchors, EHC, path, value, {"storage_heat": {"value": "stebbs"}})
    SUEWSConfig.from_dict(data).validate_for_engine()


def test_explicit_null_ohm_coef_block_rejected_at_load(anchors):
    data = _edit(anchors, BASELINE, f"{LC}.paved.ohm_coef", BARE_NULL)
    with pytest.raises(ValueError, match=re.escape("land_cover.paved.ohm_coef")):
        SUEWSConfig.from_dict(data)


def test_omission_survives_dump_and_reload(anchors):
    """Re-loading a dumped configuration does not turn an omission into a null."""
    config = SUEWSConfig.from_dict(
        _edit(anchors, CO2_ANCHOR, _ohm_path("paved", "summer_dry", "a1"), OMIT)
    )
    reloaded = SUEWSConfig.from_dict(config.model_dump(exclude_none=True))
    with pytest.raises(ValueError, match=_ohm_label("paved", "summer_dry", "a1")):
        reloaded.validate_for_engine()


def test_ohm_coef_live_edit_rejected_by_engine_handoff(anchors):
    config = SUEWSConfig.from_dict(copy.deepcopy(anchors[BASELINE]))
    config.sites[0].properties.land_cover.grass.ohm_coef.winter_dry.a2 = None
    with pytest.raises(ValueError, match=_ohm_label("grass", "winter_dry", "a2")):
        config.validate_for_engine()


# --- Anthropogenic CO2 scalars ----------------------------------------------


@pytest.mark.parametrize("field", CO2_SCALARS)
@pytest.mark.parametrize("null", [None, BARE_NULL], ids=["wrapped", "bare"])
def test_co2_method_rejects_null_scalar_at_load(anchors, field, null):
    data = _edit(anchors, CO2_ANCHOR, f"{CO2}.{field}", null)
    with pytest.raises(ValueError, match=_co2_label(field)):
        SUEWSConfig.from_dict(data)


@pytest.mark.parametrize("field", CO2_SCALARS)
def test_co2_method_omitted_scalar_rejected_at_engine_handoff(anchors, field):
    config = SUEWSConfig.from_dict(_edit(anchors, CO2_ANCHOR, f"{CO2}.{field}", OMIT))
    with pytest.raises(ValueError, match=_co2_label(field)):
        config.validate_for_engine()


@pytest.mark.parametrize("field", (*CO2_ONLY, VEHICLE))
@pytest.mark.parametrize(
    "value", [OMIT, None, BARE_NULL], ids=["omit", "wrapped", "bare"]
)
def test_non_co2_method_accepts_missing_co2_scalar(anchors, field, value):
    """Under J11 heat without CO2 (emissions 2) these stay optional (gh#2363)."""
    data = _edit(anchors, BASELINE, f"{CO2}.{field}", value)
    SUEWSConfig.from_dict(data).validate_for_engine()


@pytest.mark.parametrize("field", HEAT_METAB)
@pytest.mark.parametrize(
    ("anchor", "physics"),
    [
        (CO2_ANCHOR, {}),
        (BASELINE, DETAILED),
        (EHC, {"emissions": {"heat": "L11"}}),
    ],
    ids=["co2", "detailed", "ehc"],
)
def test_heat_method_reads_heat_metabolism(anchors, field, anchor, physics):
    """The bounds are part of QF, of the traffic CO2 or of the EHC output."""
    null = _edit(anchors, anchor, f"{CO2}.{field}", None, physics)
    with pytest.raises(ValueError, match=_co2_label(field)):
        SUEWSConfig.from_dict(null)
    omitted = _edit(anchors, anchor, f"{CO2}.{field}", OMIT, physics)
    with pytest.raises(ValueError, match=_co2_label(field)):
        SUEWSConfig.from_dict(omitted).validate_for_engine()


@pytest.mark.parametrize("field", (*HEAT_METAB, "profile_human_activity_24hr"))
@pytest.mark.parametrize("heat", ["L11", "J11", "L11_updated"])
def test_heat_method_without_co2_accepts_missing_metabolism(anchors, field, heat):
    """Without CO2, detail and EHC no output shows the heat of metabolism (#3369)."""
    for value in (BARE_NULL, OMIT):
        data = _edit(
            anchors, BASELINE, f"{CO2}.{field}", value, {"emissions": {"heat": heat}}
        )
        config = SUEWSConfig.from_dict(data)
        config.validate_for_engine()
        again = SUEWSConfig.from_df_state(config.to_df_state())
        again.validate_for_engine()


@pytest.mark.parametrize("field", ["profile_human_activity_24hr", "profile_traffic_24hr"])
@pytest.mark.parametrize("day", [{}, None, {str(h): None for h in range(1, 25)}])
def test_an_unused_day_is_the_default_in_the_state_table(anchors, field, day):
    default = _edit(anchors, BASELINE, f"{CO2}.{field}", OMIT)
    data = copy.deepcopy(default)
    _node(data, CO2)[field] = {"working_day": day, "holiday": day}
    tables = [SUEWSConfig.from_dict(d).to_df_state() for d in (data, default)]
    column = {"profile_traffic_24hr": "traffprof_24hr"}.get(field, "humactivity_24hr")
    pd.testing.assert_frame_equal(tables[0][column], tables[1][column])


@pytest.mark.parametrize("field", CO2_SCALARS)
def test_no_emissions_accepts_missing_scalar(anchors, field):
    """With emissions 0 none of the scalars is read."""
    data = _edit(anchors, BASELINE, f"{CO2}.{field}", None, {"emissions": {"value": "observed"}})
    SUEWSConfig.from_dict(data).validate_for_engine()


@pytest.mark.parametrize("field", (VEHICLE, *HEAT_METAB))
def test_statistical_heat_method_rejects_null_qf_scalar(anchors, field):
    """Heat digit 4-6 builds QF from the vehicle energy factor and heat metabolism."""
    data = _edit(anchors, BASELINE, f"{CO2}.{field}", None, {"emissions": {"heat": "L11", "co2": {"anthropogenic": "detailed"}}})
    with pytest.raises(ValueError, match=_co2_label(field)):
        SUEWSConfig.from_dict(data)


def test_statistical_heat_method_does_not_check_co2_only_scalar(anchors):
    """A CO2-only scalar is not read without CO2 and so may be null."""
    data = _edit(
        anchors,
        BASELINE,
        f"{CO2}.emission_factor_co2_fuel",
        None,
        {"emissions": {"heat": "L11", "co2": {"anthropogenic": "detailed"}}},
    )
    SUEWSConfig.from_dict(data)


def test_nested_emissions_selector_is_resolved(anchors):
    """The readable nested selector (12 = j11 + rectangular) reaches the same check."""
    data = _edit(anchors, CO2_ANCHOR, f"{CO2}.emission_factor_co2_fuel", None)
    data["model"]["physics"]["emissions"] = {
        "heat": "j11",
        "co2": {"anthropogenic": "qf_linked", "biogenic": "rectangular"},
    }
    with pytest.raises(ValueError, match=_co2_label("emission_factor_co2_fuel")):
        SUEWSConfig.from_dict(data)


# --- df_state export and SUEWSSimulation ------------------------------------


@pytest.mark.parametrize(
    ("anchor", "path", "fragment"),
    [
        (
            BASELINE,
            _ohm_path("paved", "summer_dry", "a1"),
            _ohm_label("paved", "summer_dry", "a1"),
        ),
        (
            CO2_ANCHOR,
            f"{CO2}.emission_factor_co2_fuel",
            _co2_label("emission_factor_co2_fuel"),
        ),
    ],
)
def test_df_state_export_rejects_omission(anchors, anchor, path, fragment):
    """``to_df_state`` refuses an omitted value that the run needs."""
    config = SUEWSConfig.from_dict(_edit(anchors, anchor, path, OMIT))
    with pytest.raises(ValueError, match=fragment):
        config.to_df_state()


@pytest.mark.parametrize(
    ("field", "column", "fragment"),
    [
        ("ohm_coef", ("ohm_coef", "(5, 1, 0)"), "bsoil.ohm_coef needs numbers"),
        ("ohm_threshold_summer_winter", ("ohm_threshsw", "(5,)"), None),
        ("ohm_threshold_wet_dry", ("ohm_threshwd", "(5,)"), None),
    ],
)
def test_df_state_export_keeps_null_ohm_values_missing(
    anchors, field, column, fragment
):
    """What an absent surface does not give is not exported as a real 0.

    A state in which the surface is then given an area is refused, as the
    configuration itself is.
    """
    data = copy.deepcopy(anchors[BASELINE])
    lc = data["sites"][0]["properties"]["land_cover"]
    lc["paved"]["sfr"]["value"] += lc["bsoil"]["sfr"]["value"]
    lc["bsoil"]["sfr"]["value"] = 0.0
    lc["bsoil"][field] = None

    state = SUEWSConfig.from_dict(data).to_df_state()
    assert pd.isna(state.iloc[0][column])
    SUEWSConfig.from_df_state(state).validate_for_engine()

    state["sfr_surf", "(5,)"] = 0.1
    state["sfr_surf", "(0,)"] -= 0.1
    with pytest.raises(ValueError, match=fragment or f"bsoil.{field} needs a number"):
        SUEWSConfig.from_df_state(state).validate_for_engine()


def test_df_state_export_keeps_one_left_out_ohm_coefficient_missing(anchors):
    """One coefficient left out of a block stays missing, its neighbours stay given."""
    data = copy.deepcopy(anchors[BASELINE])
    lc = data["sites"][0]["properties"]["land_cover"]
    lc["paved"]["sfr"]["value"] += lc["bsoil"]["sfr"]["value"]
    lc["bsoil"]["sfr"]["value"] = 0.0
    del lc["bsoil"]["ohm_coef"]["summer_dry"]["a1"]

    state = SUEWSConfig.from_dict(data).to_df_state()
    row = state.iloc[0]
    assert pd.isna(row["ohm_coef", "(5, 1, 0)"])
    assert not pd.isna(row["ohm_coef", "(5, 1, 1)"])

    state["sfr_surf", "(5,)"] = 0.1
    state["sfr_surf", "(0,)"] -= 0.1
    with pytest.raises(ValueError, match=_ohm_label("bsoil", "summer_dry", "a1")):
        SUEWSConfig.from_df_state(state).validate_for_engine()


@pytest.mark.parametrize(
    ("field", "column"),
    [
        ("ohm_threshold_summer_winter", ("ohm_threshsw", "(7,)")),
        ("ohm_threshold_wet_dry", ("ohm_threshwd", "(7,)")),
    ],
)
def test_df_state_export_keeps_null_snow_ohm_thresholds_missing(anchors, field, column):
    """The snow thresholds, at index 7 of the table, stay null through a round trip."""
    config = SUEWSConfig.from_dict(copy.deepcopy(anchors[BASELINE]))
    setattr(config.sites[0].properties.snow, field, None)

    state = config.to_df_state()
    assert pd.isna(state.iloc[0][column])
    assert getattr(SUEWSConfig.from_df_state(state).sites[0].properties.snow, field) is None


def test_df_state_export_skips_undeclared_block(anchors):
    """A site without ``anthropogenic_emissions`` keeps the sparse ``df_state`` export.

    ``validate_for_engine(require_land_cover=False)`` checks omissions only in
    declared blocks; the engine handoff still refuses them.
    """
    data = copy.deepcopy(anchors[BASELINE])
    del data["sites"][0]["properties"]["anthropogenic_emissions"]
    data["model"]["physics"].update(DETAILED)
    config = SUEWSConfig.from_dict(data)
    assert not config.to_df_state().empty
    with pytest.raises(ValueError, match=_co2_label("emission_heat_metabolism_max")):
        config.validate_for_engine()


@pytest.mark.parametrize("form", ["path", "mapping", "config"])
def test_simulation_refuses_omission_from_any_input(anchors, tmp_path, form):
    data = _edit(anchors, BASELINE, _ohm_path("paved", "summer_dry", "a1"), OMIT)
    if form == "path":
        source = tmp_path / "config.yml"
        source.write_text(yaml.safe_dump(data, sort_keys=False), encoding="utf-8")
        source = str(source)
    else:
        source = SUEWSConfig.from_dict(data) if form == "config" else data
    with pytest.raises(ValueError, match=_ohm_label("paved", "summer_dry", "a1")):
        SUEWSSimulation(source)


@pytest.mark.parametrize(
    ("update", "fragment"),
    [
        (
            {"land_cover": {"paved": {"ohm_coef": {"summer_dry": {"a1": None}}}}},
            re.escape("land_cover.paved.ohm_coef needs numbers for summer_dry.a1"),
        ),
        (
            {
                "anthropogenic_emissions": {
                    "co2": {"emission_heat_metabolism_min": None}
                }
            },
            _co2_label("emission_heat_metabolism_min"),
        ),
    ],
    ids=["ohm_coef", "co2"],
)
def test_partial_update_rejects_null_and_keeps_config(anchors, update, fragment):
    """A partial update that nulls a read value is refused; the simulation keeps its config."""
    sim = SUEWSSimulation(copy.deepcopy(anchors[CO2_ANCHOR]))
    before = sim.config.model_dump(exclude_none=True, mode="json")
    with pytest.raises(ValueError, match=fragment):
        sim.update_config({"sites": [{"properties": update}]})
    assert sim.config.model_dump(exclude_none=True, mode="json") == before


def test_partial_update_preserves_omission_until_handoff(anchors):
    """An unrelated partial update neither fills nor nulls an omitted value."""
    data = copy.deepcopy(anchors[BASELINE])
    del data["sites"][0]["properties"]["anthropogenic_emissions"]
    data["model"]["physics"].update(DETAILED)
    sim = SUEWSSimulation(data)
    sim.update_config({"model": {"control": {"tstep": 300}}})
    co2 = sim.config.sites[0].properties.anthropogenic_emissions.co2
    assert co2.emission_heat_metabolism_max is None
    with pytest.raises(ValueError, match=_co2_label("emission_heat_metabolism_max")):
        sim.config.validate_for_engine()


# --- Public YAML path and anchors -------------------------------------------


@pytest.mark.parametrize(
    ("anchor", "path", "fragment"),
    [
        (
            BASELINE,
            _ohm_path("bsoil", "winter_dry", "a1"),
            _ohm_label("bsoil", "winter_dry", "a1"),
        ),
        (
            CO2_ANCHOR,
            f"{CO2}.fraction_fossil_fuel_heating",
            _co2_label("fraction_fossil_fuel_heating"),
        ),
    ],
)
def test_from_yaml_rejects_null(anchors, tmp_path, anchor, path, fragment):
    path_yaml = tmp_path / "config.yml"
    path_yaml.write_text(
        yaml.safe_dump(_edit(anchors, anchor, path, None), sort_keys=False),
        encoding="utf-8",
    )
    with pytest.raises(ValueError, match=fragment):
        SUEWSConfig.from_yaml(str(path_yaml))


def test_anchors_still_load(anchors):
    """Every anchor supplies the newly checked values."""
    for name in (BASELINE, CO2_ANCHOR, EHC, DYOHM):
        SUEWSConfig.from_dict(copy.deepcopy(anchors[name])).validate_for_engine()


@pytest.mark.parametrize("method", [4, 5, 6, 14, 15, 16, 35, 36])
@pytest.mark.parametrize("value", [None, BARE_NULL], ids=["wrapped", "bare"])
def test_type_traffic_rate_rejected_under_detailed_emissions_methods(
    anchors, method, value
):
    """CO2Params.type_traffic_rate is required under detailed emissions (units digit 4-6)."""
    data = _edit(
        anchors,
        CO2_ANCHOR,
        f"{CO2}.type_traffic_rate",
        value,
        {"emissions": {"value": method}},
    )
    with pytest.raises(ValueError, match=_co2_label("type_traffic_rate")):
        SUEWSConfig.from_dict(data)


def test_type_traffic_rate_omission_rejected_at_handoff_under_detailed_method(anchors):
    data = _edit(
        anchors,
        CO2_ANCHOR,
        f"{CO2}.type_traffic_rate",
        OMIT,
        {"emissions": {"heat": "L11", "co2": {"anthropogenic": "detailed", "biogenic": "rectangular"}}},
    )
    cfg = SUEWSConfig.from_dict(data)
    with pytest.raises(ValueError, match=_co2_label("type_traffic_rate")):
        cfg.validate_for_engine()


@pytest.mark.parametrize("method", [0, 1, 12])
@pytest.mark.parametrize("value", [OMIT, None, BARE_NULL], ids=["omit", "wrapped", "bare"])
def test_type_traffic_rate_optional_outside_detailed_emissions_methods(
    anchors, method, value
):
    data = _edit(
        anchors,
        CO2_ANCHOR,
        f"{CO2}.type_traffic_rate",
        value,
        {"emissions": {"value": method}},
    )
    SUEWSConfig.from_dict(data).validate_for_engine()


def test_ohm_threshold_null_accepted_when_sfr_zero(anchors):
    """OHM weights each surface by its sfr, so one without area needs no threshold."""
    data = _edit(
        anchors,
        BASELINE,
        f"{LC}.bsoil.ohm_threshold_summer_winter",
        BARE_NULL,
        {"storage_heat": {"value": "ohm"}},
    )
    # Set bsoil sfr to 0 while keeping surface fractions summing to 1.
    lc = data["sites"][0]["properties"]["land_cover"]
    bsoil_sfr = lc["bsoil"]["sfr"]["value"]
    lc["bsoil"]["sfr"]["value"] = 0.0
    lc["paved"]["sfr"]["value"] += bsoil_sfr
    SUEWSConfig.from_dict(data).validate_for_engine()
    # Giving it an area later makes the threshold needed.
    config = SUEWSConfig.from_dict(copy.deepcopy(data))
    config.sites[0].properties.land_cover.bsoil.sfr = 0.1
    config.sites[0].properties.land_cover.paved.sfr = (
        lc["paved"]["sfr"]["value"] - 0.1
    )
    with pytest.raises(ValueError, match="ohm_threshold_summer_winter"):
        config.validate_for_engine()

    # The wet/dry threshold likewise.
    data_wd = copy.deepcopy(anchors[BASELINE])
    lc_wd = data_wd["sites"][0]["properties"]["land_cover"]
    bsoil_sfr_wd = lc_wd["bsoil"]["sfr"]["value"]
    lc_wd["bsoil"]["sfr"]["value"] = 0.0
    lc_wd["paved"]["sfr"]["value"] += bsoil_sfr_wd
    lc_wd["bsoil"]["ohm_threshold_wet_dry"] = None
    lc_wd["bsoil"]["soil_store_capacity"] = {"value": 100.0}
    SUEWSConfig.from_dict(data_wd).validate_for_engine()

    # With an area, only a surface without a soil store needs none.
    lc_wd["bsoil"]["sfr"]["value"] = 0.01
    lc_wd["paved"]["sfr"]["value"] -= 0.01
    with pytest.raises(ValueError, match="ohm_threshold_wet_dry"):
        SUEWSConfig.from_dict(data_wd)

    lc_wd["bsoil"]["soil_store_capacity"] = {"value": 0.0}
    SUEWSConfig.from_dict(data_wd).validate_for_engine()


def test_ohm_threshold_null_waits_for_an_invalid_sfr(anchors):
    """The fraction decides whether the threshold is needed, so its error comes first."""
    data = copy.deepcopy(anchors[BASELINE])
    lc = data["sites"][0]["properties"]["land_cover"]
    lc["bsoil"]["sfr"] = {"value": "bad_sfr"}
    lc["bsoil"]["ohm_threshold_summer_winter"] = None
    report = validate_config(data, forcing="off")
    assert any("bsoil.sfr" in f.message for f in report.errors), report.errors
    assert not any("ohm_threshold_summer_winter" in f.message for f in report.errors)


def test_stebbs_annual_mean_air_temp_null_gating_by_storage_heat(
    anchors,
):
    """temperature_air_annual_mean is guarded under every method except OHM (1) and 8."""
    for sh_code, extra_phys in [
        (0, {}),
        # 3 (AnOHM) is refused outright since its retirement (gh#2907).
        (5, {"ehc_surface_coupling": {"value": "explicit"}}),
        (6, {}),
    ]:
        for bad_val in (None, {"value": None}, "TBD"):
            data_read = copy.deepcopy(anchors[BASELINE])
            data_read["model"]["physics"]["storage_heat"] = {"value": sh_code}
            data_read["model"]["physics"].update(extra_phys)
            respell_options(data_read)
            data_read["sites"][0]["properties"][
                "temperature_air_annual_mean"
            ] = bad_val
            with pytest.raises(ValueError, match="temperature_air_annual_mean"):
                SUEWSConfig.from_dict(data_read)

        # The mean is no STEBBS parameter: an explicit properties.stebbs: null loads.
        data_null_block = copy.deepcopy(anchors[BASELINE])
        data_null_block["model"]["physics"]["storage_heat"] = {"value": sh_code}
        data_null_block["model"]["physics"].update(extra_phys)
        respell_options(data_null_block)
        data_null_block["sites"][0]["properties"]["stebbs"] = None
        SUEWSConfig.from_dict(data_null_block).validate_for_engine()

        # Non-default temperature_air_annual_mean survives df_state round-trip.
        data_rt = copy.deepcopy(anchors[BASELINE])
        data_rt["model"]["physics"]["storage_heat"] = {"value": sh_code}
        data_rt["model"]["physics"].update(extra_phys)
        respell_options(data_rt)
        data_rt["sites"][0]["properties"][
            "temperature_air_annual_mean"
        ] = {"value": 12.5}
        cfg_rt = SUEWSConfig.from_dict(data_rt)
        cfg_rt.validate_for_engine()
        rebuilt_rt = SUEWSConfig.from_df_state(cfg_rt.to_df_state())
        rebuilt_rt.validate_for_engine()
        rt_val = rebuilt_rt.sites[0].properties.temperature_air_annual_mean
        assert (rt_val.value if hasattr(rt_val, "value") else rt_val) == pytest.approx(
            12.5
        )

    for sh_code in (1, 8):
        for ok_val in (None, {"value": None}, "TBD"):
            data_skip = copy.deepcopy(anchors[BASELINE])
            data_skip["model"]["physics"]["storage_heat"] = {"value": sh_code}
            respell_options(data_skip)
            data_skip["sites"][0]["properties"][
                "temperature_air_annual_mean"
            ] = ok_val
            SUEWSConfig.from_dict(data_skip).validate_for_engine()

        data_skip_block = copy.deepcopy(anchors[BASELINE])
        data_skip_block["model"]["physics"]["storage_heat"] = {"value": sh_code}
        respell_options(data_skip_block)
        data_skip_block["sites"][0]["properties"]["stebbs"] = None
        cfg_skip = SUEWSConfig.from_dict(data_skip_block)
        cfg_skip.validate_for_engine()
        rebuilt = SUEWSConfig.from_df_state(cfg_skip.to_df_state())
        rebuilt.validate_for_engine()


@pytest.mark.parametrize("storage_heat", [0, 1, 6, 8])
def test_disabled_stebbs_nullification_leaves_site_air_temperatures(
    anchors, storage_heat
):
    """Clearing unread STEBBS parameters does not touch the site's climate."""
    data = copy.deepcopy(anchors[BASELINE])
    data["model"]["physics"]["storage_heat"] = {"value": storage_heat}
    props = data["sites"][0]["properties"]
    props["temperature_air_annual_mean"] = {"value": 12.5}
    props["temperature_air_month_mean_diffmax"] = {"value": 14.0}

    applied = plan_model_dependent_nullification_patches(data).apply_to_dict(data)[
        "sites"
    ][0]["properties"]

    assert applied["stebbs"]["depth_ground"] == {"value": None}
    assert applied["temperature_air_annual_mean"] == {"value": 12.5}
    assert applied["temperature_air_month_mean_diffmax"] == {"value": 14.0}


def test_annual_mean_activation_graph_matches_site_air_temperature_resolver():
    """Activation graph for properties.temperature_air_annual_mean matches resolver."""
    graph = compile_activation_graph()
    path = "sites[0].properties.temperature_air_annual_mean"
    for sh_code, coupling in [
        (0, 1),
        (1, 1),
        (3, 1),
        (5, 0),
        (5, 1),
        (6, 1),
        (7, 1),
        (8, 1),
    ]:
        physics = {
            "stebbs": {"enabled": False},
            "storage_heat": {"value": sh_code},
            "ehc_surface_coupling": {"value": coupling},
        }
        expected = "temperature_air_annual_mean" in resolve_site_air_temperature_fields(
            physics
        )
        active = graph.is_read({"model": {"physics": physics}}, path)
        assert active is expected, (sh_code, coupling, active, expected)


def test_bioco2_enh_fallback_collect_all_sentinel_vs_malformed_prerequisite(anchors):
    """Genuine -999 sentinel triggers fallback; malformed coefficient holds it back."""
    base = copy.deepcopy(anchors[CO2_ANCHOR])
    base["model"]["physics"]["emissions"] = {"heat": "J11", "co2": {"anthropogenic": "qf_linked", "biogenic": "bellucco_general"}}
    base["sites"][0]["properties"]["anthropogenic_emissions"]["co2"][
        "emission_co2_point_source"
    ] = {"value": 0.0}
    lc = base["sites"][0]["properties"]["land_cover"]
    evetr_sfr = lc["evetr"]["sfr"]["value"]
    lc["evetr"]["sfr"]["value"] = 0.0
    lc["paved"]["sfr"]["value"] += evetr_sfr
    lc["dectr"]["alpha_enh_bioco2"] = None

    # Absent evergreen with valid non-sentinel legacy coefficients: SUEWSConfig
    # accepts dectr null and active_scheme_nulls reports no null error.
    SUEWSConfig.from_dict(copy.deepcopy(base)).validate_for_engine()
    valid_rep = validate_config(copy.deepcopy(base), forcing="off")
    assert not any(
        "active_scheme_nulls" in (f.rule_id, *f.also_reported_by)
        and "alpha_enh_bioco2" in f.message
        for f in valid_rep.errors
    ), valid_rep.errors

    # Genuine -999 sentinel on absent evergreen: fallback activates, dectr null rejected.
    sentinel_doc = copy.deepcopy(base)
    sentinel_doc["sites"][0]["properties"]["land_cover"]["evetr"]["alpha_bio_co2"] = {
        "value": -999.0
    }
    with pytest.raises(ValueError, match="alpha_enh_bioco2"):
        SUEWSConfig.from_dict(copy.deepcopy(sentinel_doc))
    sentinel_rep = validate_config(sentinel_doc, forcing="off")
    assert any(
        "active_scheme_nulls" in (f.rule_id, *f.also_reported_by)
        and "alpha_enh_bioco2" in f.message
        for f in sentinel_rep.errors
    ), sentinel_rep.errors

    # Malformed prerequisite on absent evergreen: dependent dectr null check held back.
    malformed_doc = copy.deepcopy(base)
    malformed_doc["sites"][0]["properties"]["land_cover"]["evetr"]["alpha_bio_co2"] = {
        "value": "not_a_number"
    }
    malformed_rep = validate_config(malformed_doc, forcing="off")
    assert not any(
        "active_scheme_nulls" in (f.rule_id, *f.also_reported_by)
        and "alpha_enh_bioco2" in f.message
        for f in malformed_rep.errors
    ), malformed_rep.errors
    held_back = [
        blocker
        for record in malformed_rep.rule_evaluations
        if record["rule_id"] == "active_scheme_nulls"
        for blocker in record.get("blocked_by", ())
    ]
    assert held_back == ["sites[0].properties.land_cover.evetr.alpha_bio_co2"]

    # A number that is not finite is no value either, and neither is a missing one.
    for missing in (float("nan"), float("inf"), None):
        lc["evetr"]["alpha_bio_co2"] = {"value": missing}
        report = validate_config(copy.deepcopy(base), forcing="off")
        assert any(f.yaml_path.endswith("dectr.alpha_enh_bioco2") for f in report.errors)
    lc["evetr"]["alpha_bio_co2"] = {"value": 0.03}

    # Its own pair keeps the default where it is left out. The other error makes the
    # rule judge the file as it is written, without the defaults of the model.
    lc["evetr"].pop("alpha_enh_bioco2", None)
    base["model"]["physics"]["net_radiation"] = "not_a_scheme"
    report = validate_config(base, forcing="off")
    assert not any(f.yaml_path.endswith("dectr.alpha_enh_bioco2") for f in report.errors)
