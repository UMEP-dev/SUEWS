"""Unusable NetRadiationMethod codes raise fatal error 100 with sentinel outputs.

``RadMethod`` (``suews_phys_narp.f95``) decodes NetRadiationMethod for the
radiation schemes (PR #2946). The Python data model accepts only supported
codes, so its error paths are reached only by callers that bypass it, such as
WRF builds of the kernel. A native probe therefore calls ``RadMethod`` directly
with one value for each error branch:

- negative codes, including one whose last digit would otherwise name a source
- 10: below 100, last digit names no incoming longwave source
- 400: zenith-correction range, but not 100, 200 or 300
- 1000: the unsupported boundary between zenith and SPARTACUS codes (snow off and on)
- 1004: SPARTACUS range, last digit above 3 (early SPARTACUS rejection; snow off and on)
- 1010: SPARTACUS range, last digit names no incoming longwave source

and a valid control (3) that must decode without error.
"""

import subprocess
from typing import NamedTuple

from conftest import require_fortran_probe_toolchain
import pytest

pytestmark = [
    pytest.mark.physics,
    pytest.mark.core,
    pytest.mark.contract("C-NATIVE-ERROR"),
]

SENTINEL = -999

PROBE_SOURCE = """program radmethod_probe
use module_phys_narp, only: RadMethod, LDOWN_NONE, LDOWN_OBSERVED, &
                            LDOWN_CLOUD, LDOWN_AIR
use module_ctrl_const_options, only: SNOW_DISABLED, SNOW_ENABLED
use module_ctrl_error_state, only: reset_supy_error, get_supy_error
implicit none
integer :: method, snow_flag, snow_use, method_use, albedo_choice, ldown_source, code
logical :: use_narp, use_spartacus
character(len=512) :: message
character(len=8) :: source_name

read (*, *) method, snow_flag
if (snow_flag == 1) then
   snow_use = SNOW_ENABLED
else
   snow_use = SNOW_DISABLED
end if
call reset_supy_error()
call RadMethod(method, snow_use, method_use, albedo_choice, ldown_source, &
               use_narp, use_spartacus)
call get_supy_error(code, message)

! Report the source by name so the test does not depend on the LDOWN_* values
select case (ldown_source)
case (LDOWN_NONE)
   source_name = 'NONE'
case (LDOWN_OBSERVED)
   source_name = 'OBSERVED'
case (LDOWN_CLOUD)
   source_name = 'CLOUD'
case (LDOWN_AIR)
   source_name = 'AIR'
case default
   source_name = 'UNKNOWN'
end select

write (*, '(3(I0,1X),A,2(1X,L1))') code, method_use, albedo_choice, &
   trim(source_name), use_narp, use_spartacus
end program radmethod_probe
"""


class RadMethodResult(NamedTuple):
    """Fatal error code and the five RadMethod outputs for one input pair."""

    code: int
    method_use: int
    albedo_choice: int
    ldown_source: str
    use_narp: bool
    use_spartacus: bool


@pytest.fixture(scope="module")
def radmethod_probe(tmp_path_factory):
    """Compile once a probe that calls the Fortran RadMethod for one code."""
    compiler, suews = require_fortran_probe_toolchain(
        "Native RadMethod error probe",
        libraries=("libsuewsphys.a", "libsuewsutil.a", "libspartacus.a"),
        modules=(
            "module_ctrl_const_options.mod",
            "module_ctrl_error_state.mod",
            "module_phys_narp.mod",
        ),
    )
    directory = tmp_path_factory.mktemp("radmethod")
    source = directory / "probe.f95"
    source.write_text(PROBE_SOURCE, encoding="ascii")
    executable = directory / "probe"
    compiled = subprocess.run(
        [
            compiler,
            str(source),
            "-I",
            str(suews / "mod"),
            "-L",
            str(suews / "lib"),
            "-lsuewsphys",
            "-lsuewsutil",
            "-lspartacus",
            "-o",
            str(executable),
        ],
        check=False,
        capture_output=True,
        text=True,
    )
    assert compiled.returncode == 0, compiled.stderr

    def run(method: int, *, snow_enabled: bool = False) -> RadMethodResult:
        result = subprocess.run(
            [str(executable)],
            input=f"{method} {1 if snow_enabled else 0}\n",
            check=True,
            capture_output=True,
            text=True,
        )
        code, method_use, albedo_choice, ldown_source, use_narp, use_spartacus = (
            result.stdout.split()
        )
        assert use_narp in {"T", "F"}, use_narp
        assert use_spartacus in {"T", "F"}, use_spartacus
        return RadMethodResult(
            int(code),
            int(method_use),
            int(albedo_choice),
            ldown_source,
            use_narp == "T",
            use_spartacus == "T",
        )

    return run


@pytest.mark.parametrize(
    ("method", "snow_enabled"),
    [
        pytest.param(-1, False, id="negative"),
        pytest.param(-3, False, id="negative-with-source-digit"),
        pytest.param(10, False, id="below-100-no-source-digit"),
        pytest.param(400, False, id="zenith-range-unsupported"),
        pytest.param(1000, False, id="zenith-spartacus-boundary"),
        pytest.param(1000, True, id="zenith-spartacus-boundary-snow"),
        pytest.param(1004, False, id="spartacus-digit-above-3"),
        pytest.param(1004, True, id="spartacus-digit-above-3-snow"),
        pytest.param(1010, False, id="spartacus-no-source-digit"),
    ],
)
def test_unusable_net_radiation_method_is_fatal_with_sentinel_outputs(
    radmethod_probe, method, snow_enabled
):
    """Every RadMethod error branch raises code 100 and returns only sentinels."""
    result = radmethod_probe(method, snow_enabled=snow_enabled)

    assert result == RadMethodResult(
        code=100,
        method_use=SENTINEL,
        albedo_choice=SENTINEL,
        ldown_source="NONE",
        use_narp=False,
        use_spartacus=False,
    )


def test_supported_net_radiation_method_decodes_without_error(radmethod_probe):
    """Control: code 3 (NARP, longwave from air temperature and RH) is accepted."""
    result = radmethod_probe(3)

    assert result == RadMethodResult(
        code=0,
        method_use=3,
        albedo_choice=0,
        ldown_source="AIR",
        use_narp=True,
        use_spartacus=False,
    )
