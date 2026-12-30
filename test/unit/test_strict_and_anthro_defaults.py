"""Contracts for deprecated ``strict=False`` loader calls and missing AnthropogenicHeat values.

Covers the remaining #2111 data-model contracts:
1. ``SUEWSConfig.from_yaml(..., strict=False)`` and ``SUEWSConfig.from_dict(..., strict=False)``
   emit a caller-attributed ``DeprecationWarning`` stating that ``strict=False`` is
   deprecated and ignored while strict Pydantic validation continues to apply; omitting
   ``strict`` or passing ``strict=True`` emits no deprecation warning.
2. ``AnthropogenicHeat`` assumes no value: loading refuses a configuration without a
   value that the selected emissions method reads, and names it.
"""

from __future__ import annotations

from collections.abc import Callable
import copy
from importlib.resources import files
import json
from pathlib import Path
import warnings

import pytest
import yaml

from supy.data_model.configuration.publisher import generate_json_schema
from supy.data_model.core import AnthropogenicHeat, DayProfile, SUEWSConfig

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-API", "C-VALID", "C-SCHEMA"),
]


@pytest.fixture(scope="module")
def sample_dict() -> dict:
    """Return a clean parsed copy of the packaged ``sample_config.yml``."""
    text = (
        files("supy")
        .joinpath("sample_data/sample_config.yml")
        .read_text(encoding="utf-8")
    )
    return yaml.safe_load(text)


def _write_yaml(data: dict, tmp_path: Path, name: str = "config.yml") -> Path:
    """Write *data* to a temporary YAML file and return its path."""
    path = tmp_path / name
    path.write_text(yaml.safe_dump(data, sort_keys=False), encoding="utf-8")
    return path


def _heat_block(data: dict, site_idx: int = 0) -> dict:
    """Return the mutable raw ``anthropogenic_emissions.heat`` mapping."""
    return data["sites"][site_idx]["properties"]["anthropogenic_emissions"]["heat"]


# =============================================================================
# F-06: strict=False deprecation contract on from_yaml / from_dict
# =============================================================================


def test_from_yaml_strict_false_warns_once_and_attributes_to_caller(
    sample_dict: dict, tmp_path: Path
) -> None:
    """``SUEWSConfig.from_yaml(..., strict=False)`` emits one caller-level DeprecationWarning."""
    # ARRANGE
    yaml_path = _write_yaml(sample_dict, tmp_path)

    # ACT
    with warnings.catch_warnings(record=True) as caught:
        warnings.simplefilter("always")
        cfg = SUEWSConfig.from_yaml(str(yaml_path), strict=False)

    # ASSERT
    assert isinstance(cfg, SUEWSConfig)
    dep_warnings = [w for w in caught if issubclass(w.category, DeprecationWarning)]
    assert len(dep_warnings) == 1
    msg = str(dep_warnings[0].message)
    assert "SUEWSConfig.from_yaml" in msg
    assert "strict=False" in msg
    assert "deprecated" in msg
    assert "ignored" in msg
    assert "use_conditional_validation=False" in msg
    assert Path(dep_warnings[0].filename).resolve() == Path(__file__).resolve()


def test_from_dict_strict_false_warns_once_and_attributes_to_caller(
    sample_dict: dict,
) -> None:
    """``SUEWSConfig.from_dict(..., strict=False)`` emits one caller-level DeprecationWarning."""
    # ARRANGE / ACT
    with warnings.catch_warnings(record=True) as caught:
        warnings.simplefilter("always")
        cfg = SUEWSConfig.from_dict(copy.deepcopy(sample_dict), strict=False)

    # ASSERT
    assert isinstance(cfg, SUEWSConfig)
    dep_warnings = [w for w in caught if issubclass(w.category, DeprecationWarning)]
    assert len(dep_warnings) == 1
    msg = str(dep_warnings[0].message)
    assert "SUEWSConfig.from_dict" in msg
    assert "strict=False" in msg
    assert "deprecated" in msg
    assert "ignored" in msg
    assert Path(dep_warnings[0].filename).resolve() == Path(__file__).resolve()


@pytest.mark.parametrize("via_yaml", [False, True])
def test_strict_false_still_enforces_validation_on_invalid_input(
    sample_dict: dict, tmp_path: Path, via_yaml: bool
) -> None:
    """``strict=False`` warns AND still raises on invalid configuration input."""
    # ARRANGE: introduce an unknown top-level key rejected by strict validation
    bad = copy.deepcopy(sample_dict)
    bad["unexpected_top_level_key"] = 123

    # ACT / ASSERT
    with warnings.catch_warnings(record=True) as caught:
        warnings.simplefilter("always")
        with pytest.raises(ValueError, match="unexpected_top_level_key"):
            if via_yaml:
                yaml_path = _write_yaml(bad, tmp_path, "invalid.yml")
                SUEWSConfig.from_yaml(str(yaml_path), strict=False)
            else:
                SUEWSConfig.from_dict(bad, strict=False)

    dep_warnings = [w for w in caught if issubclass(w.category, DeprecationWarning)]
    assert len(dep_warnings) == 1
    assert "strict=False" in str(dep_warnings[0].message)
    assert Path(dep_warnings[0].filename).resolve() == Path(__file__).resolve()


@pytest.mark.parametrize("via_yaml", [False, True])
def test_strict_false_warns_even_when_conditional_validation_disabled(
    sample_dict: dict, tmp_path: Path, via_yaml: bool
) -> None:
    """``strict=False`` still emits DeprecationWarning when ``use_conditional_validation=False``."""
    # ARRANGE
    data = copy.deepcopy(sample_dict)

    # ACT
    with warnings.catch_warnings(record=True) as caught:
        warnings.simplefilter("always")
        if via_yaml:
            yaml_path = _write_yaml(data, tmp_path, "unchecked.yml")
            cfg = SUEWSConfig.from_yaml(
                str(yaml_path), use_conditional_validation=False, strict=False
            )
        else:
            cfg = SUEWSConfig.from_dict(
                data, use_conditional_validation=False, strict=False
            )

    # ASSERT
    assert isinstance(cfg, SUEWSConfig)
    dep_warnings = [w for w in caught if issubclass(w.category, DeprecationWarning)]
    assert len(dep_warnings) == 1
    assert "strict=False" in str(dep_warnings[0].message)
    assert Path(dep_warnings[0].filename).resolve() == Path(__file__).resolve()


@pytest.mark.parametrize("strict_kwargs", [{}, {"strict": True}])
@pytest.mark.parametrize("via_yaml", [False, True])
def test_strict_true_or_omitted_emits_no_warnings(
    sample_dict: dict, tmp_path: Path, via_yaml: bool, strict_kwargs: dict
) -> None:
    """Default or ``strict=True`` loading on a complete config emits zero warnings."""
    # ARRANGE
    data = copy.deepcopy(sample_dict)

    # ACT
    with warnings.catch_warnings(record=True) as caught:
        warnings.simplefilter("always")
        if via_yaml:
            yaml_path = _write_yaml(data, tmp_path, "clean.yml")
            cfg = SUEWSConfig.from_yaml(str(yaml_path), **strict_kwargs)
        else:
            cfg = SUEWSConfig.from_dict(data, **strict_kwargs)

    # ASSERT
    assert isinstance(cfg, SUEWSConfig)
    assert caught == []


# =============================================================================
# AnthropogenicHeat: no value is assumed
# =============================================================================


def _refusal(data: dict, tmp_path: Path | None = None) -> str:
    """Return what loading says about *data*, read from a file if there is a folder."""
    with pytest.raises(ValueError, match=r"needs (a )?number") as error:
        if tmp_path is None:
            SUEWSConfig.from_dict(data)
        else:
            SUEWSConfig.from_yaml(str(_write_yaml(data, tmp_path)))
    return str(error.value)


def _with_heat_method(sample: dict, method: str) -> dict:
    """Return a copy of *sample* that takes its heat from *method*."""
    data = copy.deepcopy(sample)
    data["model"]["physics"]["emissions"] = {"heat": method}
    return data


def test_a_value_that_is_not_given_is_missing() -> None:
    """Nothing is assumed for a block built in Python, and nothing is said yet."""
    with warnings.catch_warnings():
        warnings.simplefilter("error")
        profile = DayProfile()
        heat = AnthropogenicHeat()
    assert profile.working_day is profile.holiday is None
    assert heat.popdensnighttime is heat.ahprof_24hr is heat.popprof_24hr is None
    assert heat.popdensdaytime.working_day is heat.popdensdaytime.holiday is None


def test_observed_emissions_need_no_heat_block(sample_dict: dict) -> None:
    """With observed heat the block may be left out, and nothing is reported."""
    data = _with_heat_method(sample_dict, "observed")
    del data["sites"][0]["properties"]["anthropogenic_emissions"]["heat"]
    with warnings.catch_warnings():
        warnings.simplefilter("error")
        cfg = SUEWSConfig.from_dict(data)
    heat = cfg.sites[0].properties.anthropogenic_emissions.heat
    assert heat.popdensnighttime is None
    assert heat.popdensdaytime.working_day is heat.popdensdaytime.holiday is None
    cfg.validate_for_engine()


@pytest.mark.parametrize("via_yaml", [False, True])
def test_j11_asks_for_the_population_density_at_night(
    sample_dict: dict, tmp_path: Path, via_yaml: bool
) -> None:
    data = copy.deepcopy(sample_dict)
    del _heat_block(data)["popdensnighttime"]
    said = _refusal(data, tmp_path if via_yaml else None)
    assert "sites[0]" in said
    assert "anthropogenic_emissions.heat.popdensnighttime needs a number" in said


def test_j11_asks_for_each_value_given_by_day(sample_dict: dict) -> None:
    data = copy.deepcopy(sample_dict)
    del _heat_block(data)["popdensdaytime"]
    del _heat_block(data)["qf_a"]
    said = _refusal(data)
    for field in ("popdensdaytime", "qf_a"):
        assert f"heat.{field} needs numbers for working_day, holiday" in said


def test_one_missing_day_is_named(sample_dict: dict) -> None:
    data = copy.deepcopy(sample_dict)
    _heat_block(data)["baset_heating"] = {"working_day": 18.2}
    said = _refusal(data)
    assert "heat.baset_heating.holiday needs a number" in said
    assert "heat.baset_heating.working_day" not in said


def test_l11_asks_only_for_its_own_values(sample_dict: dict) -> None:
    data = _with_heat_method(sample_dict, "L11")
    for field in (
        *("qf_a", "qf_b", "qf_c", "baset_cooling", "ah_slope_cooling"),
        *("popdensdaytime", "popdensnighttime", "popprof_24hr", "qf0_beu"),
    ):
        del _heat_block(data)[field]
    with warnings.catch_warnings():
        warnings.simplefilter("error")
        SUEWSConfig.from_dict(data).validate_for_engine()

    del _heat_block(data)["ah_min"]
    said = _refusal(data)
    assert "heat.ah_min needs numbers for working_day, holiday" in said
    assert "ah_slope_cooling" not in said


def test_l11_updated_asks_for_what_it_needs_for_cooling(sample_dict: dict) -> None:
    data = _with_heat_method(sample_dict, "L11_UPDATED")
    del _heat_block(data)["ah_slope_cooling"]
    del _heat_block(data)["baset_cooling"]
    said = _refusal(data)
    for field in ("ah_slope_cooling", "baset_cooling"):
        assert f"heat.{field} needs numbers for working_day, holiday" in said


def test_only_the_site_with_the_gap_is_named(sample_dict: dict) -> None:
    data = copy.deepcopy(sample_dict)
    sparse = copy.deepcopy(data["sites"][0])
    sparse.update(name="SparseSite", gridiv=2)
    data["sites"].append(sparse)
    del _heat_block(data, 1)["popdensnighttime"]
    said = _refusal(data)
    assert "sites[1] (SparseSite)" in said
    assert "sites[0]" not in said


@pytest.mark.parametrize(
    "schema",
    [
        pytest.param(SUEWSConfig.model_json_schema, id="model"),
        pytest.param(generate_json_schema, id="published"),
    ],
)
def test_the_schemas_give_no_default(schema: Callable[[], dict]) -> None:
    definitions = schema()["$defs"]
    heat = definitions["AnthropogenicHeat"]["properties"]
    day = definitions["DayProfile"]["properties"]
    for field in (heat["popdensnighttime"], day["working_day"], day["holiday"]):
        assert field.get("default") is None
        assert "placeholder" not in json.dumps(field).lower()
    assert "204.58" in heat["popdensnighttime"]["range_description"]


def test_older_schemas_keep_their_defaults() -> None:
    """A file of an older version is checked by what held for that version."""
    definitions = generate_json_schema("2026.6.dev34")["$defs"]
    heat = definitions["AnthropogenicHeat"]["properties"]
    day = definitions["DayProfile"]["properties"]
    assert heat["popdensnighttime"]["default"] == pytest.approx(10.0)
    assert day["working_day"]["default"] == pytest.approx(1.0)
    assert day["holiday"]["default"] == pytest.approx(0.0)
    for field in (heat["popdensnighttime"], heat["qf_a"], heat["ahprof_24hr"]):
        assert {"type": "null"} not in field.get("anyOf", [])
