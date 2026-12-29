"""Net radiation."""

from enum import Enum

from . import links_net_radiation, links_outputs
from .provides_to import Process, owns, starts
from .read_when import NET_RADIATION, SPARTACUS_NET_RADIATION, is_in


@owns(
    # With snow, NARP also runs beside SPARTACUS or observed radiation, for the
    # part of each surface that snow covers.
    Process(
        "net_radiation.narp",
        "Radiation of the flat surfaces and of the snow on them (NARP)",
        at=("src/suews/src/suews_phys_narp.f95:NARP",),
        feeds=links_net_radiation.NET_RADIATION_NARP_LINKS,
        outputs=links_outputs.NET_RADIATION_NARP_OUTPUTS,
    ),
    Process(
        "net_radiation.spartacus",
        "Shortwave splitting and radiation between buildings, trees and ground (SPARTACUS)",
        at=(
            "src/suews/src/suews_phys_spartacus.f95:SPARTACUS",
            "src/suews/src/suews_ctrl_driver.f95:SUEWS_cal_Qn",
            "src/suews/src/suews_phys_spartacus.f95:split_shortwave_forcing",
            "src/suews/src/suews_phys_spartacus.f95:split_shortwave_perez",
            "src/suews/src/suews_phys_spartacus.f95:split_shortwave_reindl",
        ),
        feeds=links_net_radiation.NET_RADIATION_SPARTACUS_LINKS,
        outputs=links_outputs.NET_RADIATION_SPARTACUS_OUTPUTS,
    ),
)
@starts(
    OBSERVED=[],
    LDOWN_OBSERVED=["net_radiation.narp"],
    LDOWN_CLOUD=["net_radiation.narp"],
    LDOWN_AIR=["net_radiation.narp"],
    LDOWN_SURFACE=["net_radiation.narp"],
    LDOWN_CLOUD_SURFACE=["net_radiation.narp"],
    LDOWN_AIR_SURFACE=["net_radiation.narp"],
    LDOWN_ZENITH=["net_radiation.narp"],
    LDOWN_CLOUD_ZENITH=["net_radiation.narp"],
    LDOWN_AIR_ZENITH=["net_radiation.narp"],
    LDOWN_SS_OBSERVED=["net_radiation.spartacus"],
    LDOWN_SS_CLOUD=["net_radiation.spartacus"],
    LDOWN_SS_AIR=["net_radiation.spartacus"],
)
class NetRadiationMethod(Enum):
    """
    Method for calculating net all-wave radiation (Q*).

    0: OBSERVED - Uses observed Q* values from forcing file
    1: LDOWN_OBSERVED - Models Q* using NARP (Net All-wave Radiation Parameterization; Offerle et al. 2003, Loridan et al. 2011) with observed longwave down radiation (L↓) from forcing file
    2: LDOWN_CLOUD - Models Q* using NARP with L↓ estimated from cloud cover fraction
    3: LDOWN_AIR - Models Q* using NARP with L↓ estimated from air temperature and relative humidity
    11: LDOWN_SURFACE - Surface temperature variant of NARP with ``ldown: observed`` (not recommended)
    12: LDOWN_CLOUD_SURFACE - Surface temperature variant of NARP with ``ldown: cloud`` (not recommended)
    13: LDOWN_AIR_SURFACE - Surface temperature variant of NARP with ``ldown: air`` (not recommended)
    100: LDOWN_ZENITH - Zenith angle correction variant of NARP with ``ldown: observed`` (not recommended)
    200: LDOWN_CLOUD_ZENITH - Zenith angle correction variant of NARP with ``ldown: cloud`` (not recommended)
    300: LDOWN_AIR_ZENITH - Zenith angle correction variant of NARP with ``ldown: air`` (not recommended)
    1001: LDOWN_SS_OBSERVED - SPARTACUS-Surface with observed incoming longwave radiation ``ldown`` read from the forcing file, as for NARP with ``ldown: observed`` (experimental)
    1002: LDOWN_SS_CLOUD - SPARTACUS-Surface with incoming longwave radiation estimated by NARP using observed cloud fraction ``fcld``, air temperature ``Tair`` and relative humidity ``RH``, as for NARP with ``ldown: cloud``. Observed ``ldown`` is not used (experimental)
    1003: LDOWN_SS_AIR - SPARTACUS-Surface with incoming longwave radiation estimated by NARP using a modelled cloud fraction derived from observed air temperature ``Tair`` and relative humidity ``RH``, as for NARP with ``ldown: air``. Observed ``ldown`` and ``fcld`` are not used (experimental)
    """

    OBSERVED = 0
    LDOWN_OBSERVED = 1
    LDOWN_CLOUD = 2
    LDOWN_AIR = 3
    LDOWN_SURFACE = 11
    LDOWN_CLOUD_SURFACE = 12
    LDOWN_AIR_SURFACE = 13
    LDOWN_ZENITH = 100
    LDOWN_CLOUD_ZENITH = 200
    LDOWN_AIR_ZENITH = 300
    LDOWN_SS_OBSERVED = 1001
    LDOWN_SS_CLOUD = 1002
    LDOWN_SS_AIR = 1003

    def __new__(cls, value):
        obj = object.__new__(cls)
        obj._value_ = value
        # Hide non-recommended variants, but document experimental SPARTACUS options.
        if value in [11, 12, 13, 100, 200, 300]:
            obj._internal = True
        else:
            obj._internal = False
        return obj

    def __int__(self):
        return self.value

    def __repr__(self):
        return str(self.value)


@starts(FORCING=[], CONSTANT=[], PEREZ=[], REINDL=[])
class KdownSplitMethod(Enum):
    """
    Method for partitioning global horizontal irradiance into direct and diffuse components.

    1: FORCING - Uses direct normal and diffuse horizontal irradiance from forcing data, with Perez fallback when invalid
    2: CONSTANT - Uses the configured sw_dn_direct_frac direct-horizontal fraction
    3: PEREZ - Uses Perez et al. (1992), pressure-corrected DISC with static DIRINT correction
    4: REINDL - Uses the Reindl et al. (1990) diffuse-fraction correlation implemented in BEERS
    """

    FORCING = 1
    CONSTANT = 2
    PEREZ = 3
    REINDL = 4

    def __int__(self):
        return self.value

    def __repr__(self):
        return str(self.value)


_SPARTACUS = is_in(NET_RADIATION, *SPARTACUS_NET_RADIATION)


RADIATION_PROCESSES = (
    Process(
        "sun_position",
        "Position of the sun",
        at=("src/suews/src/suews_phys_narp.f95:NARP_update_SunPosition",),
        feeds=links_net_radiation.SUN_POSITION_LINKS,
        outputs=links_outputs.SUN_POSITION_OUTPUTS,
    ),
    # The driver calls it in every run. Without buildings it writes missing values only.
    Process(
        "beers",
        "Radiation at a point among the buildings (BEERS)",
        at=("src/suews/src/suews_phys_beers.f95:BEERS_cal_main",),
        feeds=links_net_radiation.BEERS_LINKS,
        outputs=links_outputs.BEERS_OUTPUTS,
    ),
    Process(
        "net_radiation",
        "Net all-wave radiation",
        at=("src/suews/src/suews_ctrl_driver.f95:SUEWS_cal_Qn",),
        feeds=links_net_radiation.NET_RADIATION_LINKS,
        outputs=links_outputs.NET_RADIATION_OUTPUTS,
    ),
    Process(
        "bulk_albedo",
        "Albedo of the whole site, for the output",
        at=("src/suews/src/suews_ctrl_driver.f95:SUEWS_update_outputLine",),
        feeds=links_net_radiation.BULK_ALBEDO_LINKS,
        outputs=links_outputs.BULK_ALBEDO_OUTPUTS,
    ),
)
