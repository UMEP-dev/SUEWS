"""Stebbs process links and outputs."""

from .links_shared import (
    BUILDINGS,
    SPARTACUS,
    SPARTACUS_BUILDINGS,
    STEBBS_STORAGE,
    both,
)
from .provides_to import goes_into, only
from .read_when import is_in, read_when

STEBBS_HEAT = read_when(is_in("model.physics.emissions", "stebbs"))

STEBBS_OUTPUTS = ("output.STEBBS.*", "output.STEBBS.Kwall_in", "output.STEBBS.Lwall_in")
STEBBS_LINKS = (
    goes_into(
        "net_radiation.spartacus",
        "Textroof_C, Textwall_C",
        when=both(SPARTACUS_BUILDINGS, STEBBS_STORAGE),
        step=1,
        outputs=only(
            "SPARTACUS.Lup",
            "SPARTACUS.Qn",
            "SPARTACUS.LTopNet",
            "SPARTACUS.Lemission",
            "SPARTACUS.LNet_Grnd",
            "SPARTACUS.LDn_Grnd",
            "SPARTACUS.LIn_Roof_*",
            "SPARTACUS.LNet_Roof_*",
            "SPARTACUS.LIn_Wall_*",
            "SPARTACUS.LNet_Wall_*",
            "SPARTACUS.LCAAbs_*",
            "SPARTACUS.LFluxDnLayerTop_*",
            "SPARTACUS.LFluxUpLayerTop_*",
            "SPARTACUS.LFluxDnLayerBase_*",
            "SPARTACUS.LFluxUpLayerBase_*",
            "SPARTACUS.LVegAbs_*",
        ),
    ),
    goes_into(
        "storage_heat",
        "QS_stebbs",
        key="1",
        when=both(BUILDINGS, STEBBS_STORAGE),
        outputs=only("SUEWS.QS"),
    ),
    goes_into(
        "storage_heat",
        "QS_stebbs",
        key="2",
        when=STEBBS_STORAGE,
        outputs=only("SUEWS.QS_Bldgs", "debug.QS_*"),
    ),
    goes_into(
        "storage_heat.ehc.implicit",
        "buildings(1)%Tair_ind",
        outputs=only("EHC.T_Indoor_EHC"),
    ),
    goes_into(
        "anthropogenic_heat",
        "QEC_bldg_tstepFA",
        when=both(BUILDINGS, SPARTACUS, STEBBS_HEAT, STEBBS_STORAGE),
        outputs=only("SUEWS.QF"),
    ),
)
