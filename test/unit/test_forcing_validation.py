"""Tests for forcing-related Pydantic models and validators (gh#1372)."""

import pytest
import yaml

from supy.data_model.core import forcing_validation
from supy.data_model.core.model import ForcingControl, ModelControl, ModelPhysics
from supy.data_model.validation.pipeline.structure_checks import validate_forcing_data

pytestmark = [pytest.mark.unit, pytest.mark.contract("C-FORCING")]


def test_forcing_control_accepts_single_path():
    """ForcingControl accepts a bare string path under .file."""
    control = ForcingControl(file="forcing.txt")
    file_value = control.file.value if hasattr(control.file, "value") else control.file
    assert file_value == "forcing.txt"


def test_forcing_control_accepts_list_of_paths():
    """ForcingControl accepts a list of paths under .file."""
    control = ForcingControl(file=["a.txt", "b.txt"])
    file_value = control.file.value if hasattr(control.file, "value") else control.file
    assert file_value == ["a.txt", "b.txt"]


def test_forcing_timestamp_reference_defaults_to_local_standard_time():
    """Omitted forcing-clock declarations preserve the 1.0 behaviour."""
    control = ForcingControl()
    reference = control.timestamp_reference
    while hasattr(reference, "value"):
        reference = reference.value
    assert reference == "local_standard_time"


def test_forcing_timestamp_reference_accepts_utc_and_rejects_civil_time():
    """UTC is opt-in; daylight-saving civil clocks remain unsupported."""
    control = ForcingControl(timestamp_reference="utc")
    reference = control.timestamp_reference
    while hasattr(reference, "value"):
        reference = reference.value
    assert reference == "utc"

    with pytest.raises(ValueError, match="timestamp_reference"):
        ForcingControl(timestamp_reference="civil_time")


def test_model_control_holds_forcing_subobject():
    """ModelControl exposes .forcing and keeps legacy forcing_file as an alias."""
    control = ModelControl(forcing={"file": "forcing.txt"})
    assert isinstance(control.forcing, ForcingControl)
    assert control.forcing_file == control.forcing.file


def test_model_control_refuses_legacy_forcing_file():
    """The loader reads only ``forcing.file``; the old ``forcing_file`` key is refused."""
    with pytest.raises(ValueError, match="forcing_file"):
        ModelControl(forcing_file={"value": "legacy.txt"})


def test_converter_moves_legacy_forcing_file():
    """``suews convert`` moves ``forcing_file`` (here a ``{value: ...}`` mapping) under ``forcing.file``."""
    from supy.util.converter.yaml_upgrade import _apply_forcing_subobject_restructure

    cfg = {"model": {"control": {"forcing_file": {"value": "legacy.txt"}}}}
    control = ModelControl(**_apply_forcing_subobject_restructure(cfg)["model"]["control"])
    assert control.forcing.file.value == "legacy.txt"
    assert control.forcing_file.value == "legacy.txt"


def test_current_schema_version_bumped_for_forcing_restructure():
    """gh#1372 forcing.file restructure must be documented in the 2026.5 entry."""
    from supy.data_model.configuration.version import CURRENT_SCHEMA_VERSION, SCHEMA_VERSIONS

    # The gh#1372 forcing+output restructure landed during the 2026.5
    # development cycle (originally the dev9 cumulative bump). That cycle
    # was collapsed into the single released "2026.5" schema in the
    # 2026.6.5 release PR (`.claude/rules/python/schema-versioning.md`), so
    # the restructure is now documented in the consolidated 2026.5 entry.
    assert "2026.5" in SCHEMA_VERSIONS
    desc = SCHEMA_VERSIONS["2026.5"]
    assert "forcing" in desc.lower()
    assert "1372" in desc

    from packaging.version import Version

    assert Version(CURRENT_SCHEMA_VERSION) >= Version("2026.5")


def test_validate_forcing_columns_against_physics_raises_for_missing_ldown():
    """T7: pure helper raises when net_radiation==11 and ldown is missing."""
    from types import SimpleNamespace

    from supy.data_model.core.forcing_validation import (
        validate_forcing_columns_against_physics,
    )

    physics = SimpleNamespace(net_radiation=SimpleNamespace(value=11))
    columns = {"iy", "id", "it", "imin", "Tair", "RH", "U", "pres", "kdown", "rain"}
    with pytest.raises(
        ValueError,
        match=r"\bldown\b.*\bnet_radiation: {narp: {ldown: observed, variant: surface}}",
    ):
        validate_forcing_columns_against_physics(columns, physics)


def test_validate_forcing_columns_against_physics_accepts_when_present():
    """Helper is silent when required column is present."""
    from types import SimpleNamespace

    from supy.data_model.core.forcing_validation import (
        validate_forcing_columns_against_physics,
    )

    physics = SimpleNamespace(net_radiation=SimpleNamespace(value=11))
    columns = {
        "iy", "id", "it", "imin", "Tair", "RH", "U", "pres", "kdown", "rain", "ldown",
    }
    # No exception expected.
    validate_forcing_columns_against_physics(columns, physics)


def test_validate_forcing_columns_against_physics_method_1_requires_ldown_not_fcld():
    """Net radiation method 1 uses observed Ldown, not cloud fraction."""
    from types import SimpleNamespace

    from supy.data_model.core.forcing_validation import (
        validate_forcing_columns_against_physics,
    )

    physics = SimpleNamespace(net_radiation=1)
    columns = {
        "iy", "id", "it", "imin", "Tair", "RH", "U", "pres", "kdown", "rain", "ldown",
    }
    validate_forcing_columns_against_physics(columns, physics)


def test_validate_forcing_columns_against_physics_unwraps_refvalue_enum():
    """YAML-shaped ModelPhysics values still trigger forcing requirements."""
    physics = ModelPhysics(net_radiation={"value": 1})
    columns = {"iy", "id", "it", "imin", "Tair", "RH", "U", "pres", "kdown", "rain"}

    with pytest.raises(
        ValueError, match=r"\bldown\b.*\bnet_radiation: {narp: {ldown: observed}}"
    ):
        forcing_validation.validate_forcing_columns_against_physics(columns, physics)


def test_validate_forcing_columns_against_physics_rejects_all_sentinel_data():
    """Filled optional columns still fail when the selected physics needs real data."""
    import pandas as pd
    from types import SimpleNamespace

    from supy.data_model.core.forcing_validation import (
        validate_forcing_columns_against_physics,
    )

    physics = SimpleNamespace(net_radiation=1)
    df = pd.DataFrame(
        {
            "iy": [2020],
            "id": [1],
            "it": [0],
            "imin": [0],
            "Tair": [5.0],
            "RH": [80.0],
            "U": [2.0],
            "pres": [1013.0],
            "kdown": [0.0],
            "rain": [0.0],
            "ldown": [-999.0],
        }
    )
    with pytest.raises(
        ValueError, match=r"ldown.*valid data.*net_radiation: {narp: {ldown: observed}}"
    ):
        validate_forcing_columns_against_physics(df, physics)


def test_validate_forcing_columns_against_physics_rejects_nonfinite_data():
    """An active requirement needs finite data at every forcing row."""
    import pandas as pd
    from types import SimpleNamespace

    from supy.data_model.core.forcing_validation import (
        validate_forcing_columns_against_physics,
    )

    physics = SimpleNamespace(soil_moisture=1)
    df = pd.DataFrame({"sm": [0.2, float("inf")]})

    with pytest.raises(ValueError, match=r"sm.*valid data"):
        validate_forcing_columns_against_physics(df, physics)


def test_partly_missing_observed_sm_names_rows_and_cause():
    """A leading-edge sm gap names the missing rows, the cause and a remedy."""
    import pandas as pd
    from types import SimpleNamespace

    from supy.data_model.core.forcing_validation import (
        validate_forcing_columns_against_physics,
    )

    index = pd.date_range("2012-01-01 00:05", periods=14, freq="5min")
    df = pd.DataFrame({"sm": [-999.0] * 11 + [107.1, 107.0, 106.9]}, index=index)
    with pytest.raises(ValueError) as caught:
        validate_forcing_columns_against_physics(df, SimpleNamespace(soil_moisture=1))
    message = str(caught.value)
    assert "must contain valid data when model.physics.soil_moisture: observed" in message
    assert "11 of 14 row(s) missing, first 2012-01-01 00:05:00, last 2012-01-01 00:55:00" in message
    assert "never extrapolated" in message
    assert "at or after 2012-01-01 01:00:00" in message

    df.iloc[3:5, 0] = -999.0
    df.iloc[:3, 0] = 100.0
    df.iloc[5:11, 0] = 100.0
    with pytest.raises(ValueError, match="gap-free over the run period"):
        validate_forcing_columns_against_physics(df, SimpleNamespace(soil_moisture=1))


@pytest.mark.parametrize(
    ("snow_use", "net_radiation", "must_fail"),
    (
        (0, 0, False),
        (0, 3, False),
        (1, 3, False),
        (1, 0, True),
    ),
)
def test_snow_requirement_uses_both_physics_selectors(
    snow_use,
    net_radiation,
    must_fail,
):
    """Require valid observed snow only for snow with observed radiation."""
    import pandas as pd
    from types import SimpleNamespace

    from supy.data_model.core.forcing_validation import (
        validate_forcing_columns_against_physics,
    )

    physics = SimpleNamespace(snow_use=snow_use, net_radiation=net_radiation)
    forcing = pd.DataFrame({"snow": [-999.0], "qn": [100.0], "kdown": [100.0]})

    if must_fail:
        with pytest.raises(
            ValueError,
            match=(
                r"snow.*valid data when model\.physics\.snow: enabled"
                r" and model\.physics\.net_radiation: observed"
            ),
        ):
            validate_forcing_columns_against_physics(forcing, physics)
    else:
        validate_forcing_columns_against_physics(forcing, physics)


def test_snow_requirement_matches_conditions_on_the_same_grid():
    """Do not combine selector values selected by different grid cells."""
    import pandas as pd
    from types import SimpleNamespace

    from supy.data_model.core.forcing_validation import (
        validate_forcing_columns_against_physics,
    )

    forcing = pd.DataFrame({"snow": [-999.0], "qn": [100.0], "kdown": [100.0]})
    split_across_grids = SimpleNamespace(
        snow_use=[1, 0],
        net_radiation=[3, 0],
    )
    validate_forcing_columns_against_physics(forcing, split_across_grids)

    active_on_first_grid = SimpleNamespace(
        snow_use=[1, 0],
        net_radiation=[0, 3],
    )
    with pytest.raises(ValueError, match=r"snow.*valid data"):
        validate_forcing_columns_against_physics(forcing, active_on_first_grid)


def test_validate_forcing_columns_accepts_full_per_vegetation_lai_with_bulk_missing():
    """laimethod=0 can use full per-vegetation LAI even when bulk lai is sentinel."""
    import pandas as pd
    from types import SimpleNamespace

    from supy.data_model.core.forcing_validation import (
        validate_forcing_columns_against_physics,
    )

    physics = SimpleNamespace(laimethod=0)
    df = pd.DataFrame(
        {
            "lai": [-999.0, -999.0],
            "lai_evetr": [1.0, 1.1],
            "lai_dectr": [2.0, 2.1],
            "lai_grass": [3.0, 3.1],
        }
    )

    validate_forcing_columns_against_physics(df, physics)


def test_observed_lai_requires_a_forcing_source():
    """The missing column error gives the public field path and its value."""
    physics = ModelPhysics(leaf_area_index="observed")
    with pytest.raises(
        ValueError, match=r"'lai'.*required when model\.physics\.leaf_area_index: observed"
    ) as error:
        forcing_validation.validate_forcing_columns_against_physics({"kdown"}, physics)
    assert "laimethod" not in str(error.value)


def test_validate_forcing_columns_rejects_invalid_effective_per_vegetation_lai():
    """Any invalid effective LAI source must fail under laimethod=0."""
    import pandas as pd
    from types import SimpleNamespace

    from supy.data_model.core.forcing_validation import (
        validate_forcing_columns_against_physics,
    )

    physics = SimpleNamespace(laimethod=0)
    df = pd.DataFrame(
        {
            "lai": [2.0, 2.0],
            "lai_evetr": [1.0, -999.0],
            "lai_dectr": [2.0, 2.1],
            "lai_grass": [3.0, 3.1],
        }
    )

    with pytest.raises(ValueError, match=r"lai.*valid data.*leaf_area_index: observed"):
        validate_forcing_columns_against_physics(df, physics)


def test_validate_forcing_columns_rejects_partial_lai_with_invalid_fallback():
    """A missing per-veg LAI class falls back to bulk lai, so invalid bulk fails."""
    import pandas as pd
    from types import SimpleNamespace

    from supy.data_model.core.forcing_validation import (
        validate_forcing_columns_against_physics,
    )

    physics = SimpleNamespace(laimethod=0)
    df = pd.DataFrame(
        {
            "lai": [-999.0, -999.0],
            "lai_evetr": [1.0, 1.1],
        }
    )

    with pytest.raises(ValueError, match=r"lai.*valid data.*leaf_area_index: observed"):
        validate_forcing_columns_against_physics(df, physics)


def test_validate_forcing_columns_accepts_full_per_surface_wuh_with_bulk_missing():
    """water_use=observed can use full per-surface wuh even when bulk wuh is sentinel."""
    import pandas as pd
    from types import SimpleNamespace

    from supy.data_model.core.forcing_validation import (
        validate_forcing_columns_against_physics,
    )

    physics = SimpleNamespace(water_use=1)
    df = pd.DataFrame(
        {
            "wuh": [-999.0, -999.0],
            "wuh_paved": [0.1, 0.2],
            "wuh_bldgs": [0.1, 0.2],
            "wuh_evetr": [0.1, 0.2],
            "wuh_dectr": [0.1, 0.2],
            "wuh_grass": [0.1, 0.2],
            "wuh_bsoil": [0.1, 0.2],
            "wuh_water": [0.1, 0.2],
        }
    )

    validate_forcing_columns_against_physics(df, physics)


def test_validate_forcing_columns_accepts_bulk_wuh_fallback():
    """water_use=observed accepts a bulk wuh column shared across all surfaces."""
    import pandas as pd
    from types import SimpleNamespace

    from supy.data_model.core.forcing_validation import (
        validate_forcing_columns_against_physics,
    )

    physics = SimpleNamespace(water_use=1)
    df = pd.DataFrame({"wuh": [0.5, 0.3]})

    validate_forcing_columns_against_physics(df, physics)


def test_validate_forcing_columns_rejects_missing_wuh():
    """water_use=observed requires a wuh column; none present must fail."""
    import pandas as pd
    from types import SimpleNamespace

    from supy.data_model.core.forcing_validation import (
        validate_forcing_columns_against_physics,
    )

    physics = SimpleNamespace(water_use=1)
    df = pd.DataFrame({"kdown": [100.0, 120.0]})

    with pytest.raises(ValueError, match=r"wuh.*required.*water_use: observed"):
        validate_forcing_columns_against_physics(df, physics)


def test_validate_forcing_columns_rejects_all_sentinel_wuh():
    """A bulk wuh of all -999 (and no per-surface) must fail under water_use=observed."""
    import pandas as pd
    from types import SimpleNamespace

    from supy.data_model.core.forcing_validation import (
        validate_forcing_columns_against_physics,
    )

    physics = SimpleNamespace(water_use=1)
    df = pd.DataFrame({"wuh": [-999.0, -999.0]})

    with pytest.raises(ValueError, match=r"wuh.*valid data.*water_use: observed"):
        validate_forcing_columns_against_physics(df, physics)


def test_validate_forcing_columns_rejects_invalid_per_surface_wuh():
    """Any invalid per-surface wuh source must fail under water_use=observed."""
    import pandas as pd
    from types import SimpleNamespace

    from supy.data_model.core.forcing_validation import (
        validate_forcing_columns_against_physics,
    )

    physics = SimpleNamespace(water_use=1)
    df = pd.DataFrame(
        {
            "wuh": [0.5, 0.5],
            "wuh_paved": [0.1, -999.0],
            "wuh_bldgs": [0.1, 0.2],
            "wuh_evetr": [0.1, 0.2],
            "wuh_dectr": [0.1, 0.2],
            "wuh_grass": [0.1, 0.2],
            "wuh_bsoil": [0.1, 0.2],
            "wuh_water": [0.1, 0.2],
        }
    )

    with pytest.raises(ValueError, match=r"wuh.*valid data.*water_use: observed"):
        validate_forcing_columns_against_physics(df, physics)


def test_python_rust_whitelist_parity():
    """gh#1372 cross-language guard: Python and Rust must agree on the
    per-landcover whitelist, surface short codes, baseline-required set,
    and the -999 sentinel. Drift would silently produce divergent
    forcing handling in the two readers.
    """
    import re
    from pathlib import Path

    from supy._load import (
        BASELINE_DATETIME_FORCING_SET,
        BASELINE_FORCING_COLUMNS_SET,
        FORCING_OPTIONAL_FILL,
        LAI_LANDCOVER_SUFFIXES,
        LANDCOVER_SUFFIXES,
        PER_LANDCOVER_FORCING_VARS,
        WUH_LANDCOVER_SUFFIXES,
    )

    rust_src = Path(__file__).resolve().parents[2] / "src" / "suews_bridge" / "src" / "forcing.rs"
    text = rust_src.read_text(encoding="utf-8")
    rust_io_src = Path(__file__).resolve().parents[2] / "src" / "suews_bridge" / "src" / "forcing_io.rs"
    text_io = rust_io_src.read_text(encoding="utf-8")

    def _list(name: str) -> set[str]:
        import re

        # old form: const &[&str]
        match = re.search(
            rf"const {name}: &\[&str\] = &\[(.*?)\];",
            text,
            re.DOTALL,
        )
        if match:
            return set(re.findall(r'"([^"]+)"', match.group(1)))

        # new form: pub static &[&PerLandcoverVar]
        match = re.search(
            rf"pub static {name}: &\[\&PerLandcoverVar\] = &\[(.*?)\];",
            text,
            re.DOTALL,
        )
        if match:
            return set(re.findall(r"&([A-Za-z0-9_]+)", match.group(1)))

        raise AssertionError(f"{name} not found in forcing.rs")

    rust_per_landcover_vars = _list("PER_LANDCOVER_FORCING_VARS")
    assert set((var.lower() for var in rust_per_landcover_vars)) == set(PER_LANDCOVER_FORCING_VARS)
    assert _list("LANDCOVER_SUFFIXES") == set(LANDCOVER_SUFFIXES)
    assert _list("LAI_LANDCOVER_SUFFIXES") == set(LAI_LANDCOVER_SUFFIXES)
    assert _list("WU_LANDCOVER_SUFFIXES") == set(WUH_LANDCOVER_SUFFIXES)
    assert _list("BASELINE_FORCING_COLUMNS") == {c.lower() for c in BASELINE_DATETIME_FORCING_SET|BASELINE_FORCING_COLUMNS_SET}

    unused_canonical_match = re.search(
        r"let unused_canonical = \[(.*?)\];", text_io, re.DOTALL
    )
    assert unused_canonical_match is not None, (
        "Rust reader must explicitly accept canonical columns that are not "
        "passed into the 30-column kernel block"
    )
    assert set(re.findall(r'"([^"]+)"', unused_canonical_match.group(1))) == {"wdir"}

    fill_match = re.search(r"const FORCING_OPTIONAL_FILL: f64 = ([-\d.]+);", text_io)
    assert fill_match is not None, "FORCING_OPTIONAL_FILL not found in forcing_io.rs"
    assert float(fill_match.group(1)) == FORCING_OPTIONAL_FILL


def test_validate_forcing_columns_against_physics_handles_plain_int_physics():
    """Helper accepts both RefValue-wrapped and bare int physics values."""
    from types import SimpleNamespace

    from supy.data_model.core.forcing_validation import (
        validate_forcing_columns_against_physics,
    )

    physics = SimpleNamespace(net_radiation=11)  # bare int, not RefValue
    columns = {"iy", "id", "it", "imin", "Tair", "RH", "U", "pres", "kdown", "rain"}
    with pytest.raises(ValueError, match=r"\bldown\b"):
        validate_forcing_columns_against_physics(columns, physics)


@pytest.mark.parametrize(
    ("start", "end", "says"),
    [
        # The file has January 2012, and names each hour by its end.
        ("2012-01-01", "2012-01-31", None),
        ("2012-01-01 01:00", "2012-01-31 23:00", None),
        (None, None, None),
        ("2012-01-01", "2012-02-05", "2012-02-06 00:00:00"),
        ("2011-12-31", None, "2011-12-31 00:05:00"),
        ("soon", None, "Could not check the forcing"),
    ],
)
def test_the_validator_compares_the_period_with_the_forcing(
    tmp_path, short_sample_yaml_path, start, end, says
):
    """As a run does, whether the configuration names one file or a list."""
    forcing = str(short_sample_yaml_path.with_name("Kc_2012_data_60_jan.txt"))
    path = tmp_path / "config.yml"
    for named in (forcing, [forcing]):
        control = {"start_time": start, "end_time": {"value": end}, "tstep": 300}
        control["forcing"] = {"file": named}
        document = {"model": {"control": control}}
        path.write_text(yaml.safe_dump(document), encoding="utf-8")
        errors, _ = validate_forcing_data(str(path))
        assert len(errors) == (0 if says is None else 1), errors
        for error in errors:
            assert "model.control.start_time/end_time: " in error
            assert says in error
