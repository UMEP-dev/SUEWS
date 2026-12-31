"""SUEWSConfig YAML I/O round-trips and error handling.

One file for the from_yaml/to_yaml surface:

* ``from_yaml`` error handling (formerly ``test_from_yaml_errors.py``):
  schema-drift hints added in #1303 (TypeError wrapping, extra_forbidden
  hints, detected-vs-current version naming) and the gh#1530 dict-input
  hardening follow-ups (safe YAML loading, loud unknown keys, validated
  assignment).

* ``to_yaml`` round-trips (formerly ``test_to_yaml_roundtrip.py``):
  lossless round-tripping, clean exports, and the gh#1569 guarantee that
  serialising a config emits no Pydantic serializer warnings.
"""

from copy import deepcopy
from functools import lru_cache
from pathlib import Path
import tempfile
import warnings

from edited_sample import in_plain_numbers, sample_with
import numpy as np
import pandas as pd
from pydantic import ValidationError
import pytest
import yaml

from supy._env import trv_supy_module
from supy._run_rust import config_to_engine_yaml  # ruff: ignore[import-private-name]
from supy.data_model.configuration import CURRENT_SCHEMA_VERSION
from supy.data_model.core.config import SUEWSConfig
from supy.data_model.core.model import LAIMethod
from supy.data_model.core.type import Reference, RefValue
from supy.data_model.validation.normalise import normalise_config
from supy.data_model.validation.pipeline.structure_checks import (
    find_extra_parameters_from_schema,
)

pytestmark = [pytest.mark.unit, pytest.mark.contract("C-ROUNDTRIP", "C-VALID")]


# ===========================================================================
# from_yaml error handling -- formerly test_from_yaml_errors.py
# ===========================================================================

_YAML_LOADER = getattr(yaml, "CSafeLoader", yaml.SafeLoader)
_YAML_DUMPER = getattr(yaml, "CSafeDumper", yaml.SafeDumper)


def _load_yaml(text_or_stream):
    return yaml.load(text_or_stream, Loader=_YAML_LOADER)


@lru_cache(maxsize=1)
def _sample_config_template() -> dict:
    """Load the packaged sample configuration once per process."""
    path = trv_supy_module / "sample_data" / "sample_config.yml"
    with path.open(encoding="utf-8") as f:
        return _load_yaml(f)


@pytest.fixture
def sample_config_dict() -> dict:
    """Load the packaged sample configuration as a mutable dict."""
    return deepcopy(_sample_config_template())


def _write_yaml(tmp_path: Path, data: dict) -> Path:
    """Serialise `data` to a YAML file under `tmp_path` and return the path."""
    target = tmp_path / "drifted.yml"
    with target.open("w", encoding="utf-8") as f:
        yaml.dump(data, f, Dumper=_YAML_DUMPER, sort_keys=False)
    return target


@pytest.mark.cfg
class TestSiteLongitudeInput:
    """The validated dict and YAML routes accept lng and preserve authored errors."""

    @staticmethod
    def _load(data, tmp_path, entry):
        if entry == "yaml":
            return SUEWSConfig.from_yaml(str(_write_yaml(tmp_path, data)))
        return SUEWSConfig.from_dict(data)

    @pytest.mark.parametrize("entry", ["dict", "yaml"])
    @pytest.mark.parametrize("key", ["lon", "lng", None])
    @pytest.mark.parametrize("wrapped", [False, True])
    @pytest.mark.parametrize("value", [0.0, 23.5])
    def test_source_to_resolved_yaml(self, sample_config_dict, tmp_path, entry, key, wrapped, value):
        properties = sample_config_dict["sites"][0]["properties"]
        properties.pop("lng")
        if key is not None:
            properties[key] = {"value": value} if wrapped else value
        original = deepcopy(sample_config_dict)
        if key == "lon":
            with pytest.raises(ValueError, match=r"sites\[gridiv=1\]\.properties\.lon"):
                self._load(sample_config_dict, tmp_path, entry)
        elif key is None:
            with pytest.raises(ValueError, match=r"sites\[gridiv=1\]\.properties\.lng"):
                self._load(sample_config_dict, tmp_path, entry)
        else:
            config = self._load(sample_config_dict, tmp_path, entry)
            longitude = config.sites[0].properties.lng
            assert getattr(longitude, "value", longitude) == pytest.approx(value)
            resolved = _load_yaml(config_to_engine_yaml(config))["sites"][0]["properties"]
            assert "lon" not in resolved
            longitude = resolved["lng"]
            assert (longitude["value"] if isinstance(longitude, dict) else longitude) == pytest.approx(value)
        assert sample_config_dict == original

    @pytest.mark.parametrize("entry", ["dict", "yaml"])
    @pytest.mark.parametrize("canonical,alias", [(0, 0), (23.5, 0), (None, 23.5), (0, None)])
    def test_duplicate_spellings_fail_with_site_path(self, sample_config_dict, tmp_path, entry, canonical, alias):
        later = deepcopy(sample_config_dict["sites"][0])
        later["gridiv"] = 27
        later["properties"].update(lng=canonical, lon=alias)
        sample_config_dict["sites"].append(later)
        with pytest.raises(ValueError, match=r"sites\[gridiv=27\]\.properties\.lon") as exc:
            self._load(sample_config_dict, tmp_path, entry)
        assert "extra_forbidden" in str(exc.value)

    def test_validation_reader_renames_nothing(self):
        """The validator's reader renames no older spelling (gh#2671); metadata stays intact."""
        data = {
            "lon": "root",
            "metadata": {"lon": 8, "lng": 9},
            "sites": [
                {
                    "properties": {
                        "lon": {"value": 0, "ref": {"lon": "citation"}},
                        "metadata": {"lon": 10, "lng": 11},
                        "land_cover": {"paved": {"soildepth": {"value": 1}}},
                    }
                }
            ],
        }
        expected = deepcopy(data)
        assert normalise_config(data).data == expected
        assert data == expected

    def test_reference_only_input_keeps_canonical_fast_path(self, sample_config_dict, tmp_path):
        ref = {"desc": "Longitude survey", "ID": "grid-1"}
        authored = {"value": 0.0, "ref": ref}
        sample_config_dict["sites"][0]["properties"]["lng"] = deepcopy(authored)
        path = _write_yaml(tmp_path, sample_config_dict)
        original_bytes = path.read_bytes()
        read = normalise_config(sample_config_dict).data
        assert read["sites"][0]["properties"]["lng"] == authored
        loaded = SUEWSConfig.from_yaml(str(path)).sites[0].properties.lng
        assert loaded.value == 0
        assert loaded.ref.desc == ref["desc"]
        assert loaded.ref.ID == ref["ID"]
        assert path.read_bytes() == original_bytes

    @pytest.mark.parametrize("entry", ["dict", "yaml"])
    @pytest.mark.parametrize("value", [None, "wrong", -999, float("nan"), float("inf")])
    def test_invalid_alias_value_is_not_replaced_by_default(self, sample_config_dict, tmp_path, entry, value):
        properties = sample_config_dict["sites"][0]["properties"]
        properties.pop("lng")
        properties["lon"] = {"value": value}
        with pytest.raises(ValueError, match=r"sites\[gridiv=1\]\.properties\.lon"):
            self._load(sample_config_dict, tmp_path, entry)

    def test_phase_a_reports_only_actual_site_alias_folds(self):
        from supy.data_model.validation.pipeline.structure_checks import _normalise_phase_a_compatibility

        data = {
            "metadata": {"lon": 8},
            "sites": [
                {"properties": {"lng": 0}},
                {"properties": {"lon": {"value": 23.5}}},
                {"properties": {"lon": 0}},
            ],
        }
        original = deepcopy(data)
        normalised = _normalise_phase_a_compatibility(data)
        assert normalised == original
        assert data == original

    def test_unchecked_input_keeps_spelling_without_resolving_defaults(self, sample_config_dict):
        """Unchecked data keeps older spellings (gh#2671) and still needs full validation."""
        props = sample_config_dict["sites"][0]["properties"]
        props["lon"] = props.pop("lng")
        paved = props["land_cover"]["paved"]
        value = paved.pop("soil_depth")
        paved["soildepth"] = value
        unchecked = SUEWSConfig.from_dict(sample_config_dict, use_conditional_validation=False)
        raw = unchecked.sites[0]["properties"]
        assert raw["land_cover"]["paved"]["soildepth"] == value
        assert "soil_depth" not in raw["land_cover"]["paved"]
        assert raw["lon"] == props["lon"]
        assert "lng" not in raw
        with pytest.raises(ValueError, match=r"sites\[gridiv=1\]\.properties\.lon"):
            SUEWSConfig.from_dict(sample_config_dict)


@pytest.mark.cfg
class TestFromYamlDriftHints:
    """Parse failures surface actionable schema-drift hints."""

    def test_valid_yaml_still_parses(self, sample_config_dict, tmp_path):
        """Positive control: the packaged sample still loads cleanly."""
        # ARRANGE
        path = _write_yaml(tmp_path, sample_config_dict)

        # ACT
        config = SUEWSConfig.from_yaml(str(path))

        # ASSERT
        assert config.name == "sample_config"

    def test_extra_forbidden_gets_drift_hint(self, sample_config_dict, tmp_path):
        """A stray field on a nested `extra=forbid` model triggers the hint.

        `SUEWSConfig` itself uses `extra="allow"`, but nested models
        (e.g. `SiteProperties`) forbid extras, so we trigger the drift smell
        there.
        """
        # ARRANGE
        drifted = dict(sample_config_dict)
        drifted["sites"][0]["properties"]["removed_field_from_old_release"] = 42
        path = _write_yaml(tmp_path, drifted)

        # ACT / ASSERT
        with pytest.raises(ValueError) as excinfo:
            SUEWSConfig.from_yaml(str(path))

        # A YAML that already declares the current schema is not drifted:
        # converting it would change nothing, so no conversion is suggested.
        message = str(excinfo.value)
        assert "removed_field_from_old_release" in message
        assert f"already declares the current schema version ({CURRENT_SCHEMA_VERSION})" in message
        assert "suews-convert" not in message

    def test_typeerror_path_gets_drift_hint(
        self, sample_config_dict, tmp_path, monkeypatch
    ):
        """A raw TypeError from validation is wrapped with the drift hint."""
        # ARRANGE: force a TypeError through from_yaml. We monkeypatch the
        # config-construction step to mimic what union dispatch does when
        # drifted YAML reaches a model with a kwarg-strict __init__.
        path = _write_yaml(tmp_path, sample_config_dict)

        def raise_type_error(_cls, _data):
            raise TypeError(
                "RefValue.__init__() got an unexpected keyword argument 'working_day'"
            )

        monkeypatch.setattr(SUEWSConfig, "model_validate", classmethod(raise_type_error))
        with pytest.raises(ValueError) as excinfo:
            SUEWSConfig.from_yaml(str(path))

        # ASSERT
        message = str(excinfo.value)
        assert "suspected schema drift" in message
        assert "suews-convert -i <old.yml>" in message
        assert "RefValue.__init__()" in message
        assert f"Current schema version:  {CURRENT_SCHEMA_VERSION}" in message

    def test_drift_hint_names_detected_schema_version(
        self, sample_config_dict, tmp_path
    ):
        """A reused label with incompatible content names the release-selection refusal."""
        # ARRANGE
        drifted = dict(sample_config_dict)
        drifted["schema_version"] = "2025.12"
        drifted["sites"][0]["properties"]["from_an_old_release"] = True
        path = _write_yaml(tmp_path, drifted)

        # ACT / ASSERT
        with pytest.raises(ValueError) as excinfo:
            SUEWSConfig.from_yaml(str(path))

        message = str(excinfo.value)
        assert "label '2025.12': no release fits" in message
        assert "Candidates:" in message
        assert "-f <release tag>" in message

    def test_unsigned_yaml_hint_requests_from_ver(self, sample_config_dict, tmp_path):
        """Unsigned YAMLs must not be told to run the bare suews-convert command.

        The CLI rejects unsigned YAMLs unless `-f/--from` is supplied, so
        the hint must advertise that flag and must not claim a spurious
        "Detected schema version: <current>" that was only there because
        from_yaml stamped CURRENT_SCHEMA_VERSION as a default.
        """
        # ARRANGE - strip the signature to mimic a pre-schema-version release
        drifted = dict(sample_config_dict)
        drifted.pop("schema_version", None)
        drifted["sites"][0]["properties"]["from_an_old_release"] = True
        path = _write_yaml(tmp_path, drifted)

        # ACT / ASSERT
        with pytest.raises(ValueError) as excinfo:
            SUEWSConfig.from_yaml(str(path))

        message = str(excinfo.value)
        assert "No schema_version field in YAML" in message
        assert "-f <release-tag>" in message
        assert f"Detected schema version: {CURRENT_SCHEMA_VERSION}" not in message


@pytest.mark.cfg
@pytest.mark.parametrize(
    "build",
    [SUEWSConfig.model_validate, pytest.param(lambda data: SUEWSConfig(**data), id="init")],
)
class TestDirectConstruction:
    """Normalising a configuration must leave the caller's dictionaries usable."""

    def test_retry_uses_retained_ohm_settings(self, build, sample_config_dict, tmp_path):
        data = sample_config_dict
        ohm = data["model"]["physics"]["storage_heat"]["ohm"]
        site = data["sites"][0]
        name = site["name"]
        site["name"] = 5
        # A timezone enum compares equal to the original number.
        before = yaml.safe_dump(data)
        with pytest.raises(ValidationError, match=r"sites\.0\.name"):
            build(data)
        assert yaml.safe_dump(data) == before
        assert data["model"]["physics"]["storage_heat"]["ohm"] is ohm

        site["name"] = name
        ohm["include_qf"] = True
        before = yaml.safe_dump(data)
        for filename, load in (
            ("direct.yml", build),
            ("from_dict.yml", SUEWSConfig.from_dict),
        ):
            config = load(data)
            assert yaml.safe_dump(data) == before
            assert data["model"]["physics"]["storage_heat"]["ohm"] is ohm
            target = tmp_path / filename
            config.to_yaml(str(target))
            saved = _load_yaml(target.read_text(encoding="utf-8"))
            assert saved["model"]["physics"]["storage_heat"]["ohm"]["include_qf"] is True

    def test_repeated_unlabelled_input_keeps_aliases(self, build, sample_config_dict):
        data = sample_config_dict
        data.pop("schema_version")
        physics = data["model"]["physics"]
        constant = physics["kdown_split_method"]["constant"]
        site = data["sites"][0]
        timezone = site["properties"]["timezone"]
        offset = timezone["value"]
        second = deepcopy(site)
        second["gridiv"] = 2
        second["properties"]["timezone"] = timezone
        data["sites"].append(second)
        before = deepcopy(data)

        first = build(data).model_dump(mode="json")
        assert build(data).model_dump(mode="json") == first
        assert data == before
        assert physics["snow"] == "disabled"
        assert physics["kdown_split_method"]["constant"] is constant
        assert all(s["properties"]["timezone"] is timezone for s in data["sites"])
        assert timezone["value"] is offset

    @pytest.mark.parametrize("label", [CURRENT_SCHEMA_VERSION, "2026.5"])
    def test_null_sites_still_gives_list_error(self, build, sample_config_dict, label):
        data = sample_config_dict
        data.update(schema_version=label, sites=None)
        before = deepcopy(data)
        with pytest.raises(ValidationError) as error:
            build(data)
        assert [(e["loc"], e["type"]) for e in error.value.errors()] == [
            (("sites",), "list_type")
        ]
        assert data == before

    def test_retry_keeps_direct_numeric_option_support(self, build, sample_config_dict):
        data = sample_config_dict
        data["model"]["physics"]["stability"] = 4
        site = data["sites"][0]
        name = site["name"]
        site["name"] = 5
        with pytest.raises(ValidationError, match=r"sites\.0\.name"):
            build(data)
        site["name"] = name
        assert int(build(data).model.physics.stability.value) == 4
        with pytest.raises(ValueError, match="codes are no longer read"):
            SUEWSConfig.from_dict(data)

    def test_live_config_and_embedded_model(self, build, sample_config_dict):
        config = build(sample_config_dict)
        config.name = "updated"
        assert config.name == "updated"
        assert SUEWSConfig.model_validate(config) is config

        sample_config_dict["model"] = config.model
        other = build(sample_config_dict)
        other.model.control.tstep = 600
        assert config.model.control.tstep != other.model.control.tstep


class TestDictInputHardening:
    """gh#1530 follow-ups: safe YAML loading and loud unknown-key handling."""

    def test_from_yaml_rejects_python_object_tags(self, sample_config_dict, tmp_path):
        """from_yaml must not construct arbitrary Python objects from tags.

        yaml.FullLoader resolves ``!!python/name:os.system`` to the live
        function; safe loading must reject the tag at parse time instead.
        """
        tagged = dict(sample_config_dict)
        tagged["description"] = "PLACEHOLDER_FOR_TAG"
        path = _write_yaml(tmp_path, tagged)
        text = path.read_text(encoding="utf-8")
        path.write_text(
            text.replace("PLACEHOLDER_FOR_TAG", "!!python/name:os.system"),
            encoding="utf-8",
        )

        with pytest.raises(yaml.YAMLError):
            SUEWSConfig.from_yaml(str(path))

    def test_unknown_top_level_key_raises(self, sample_config_dict):
        """Unknown top-level keys must raise, not be silently retained."""
        drifted = dict(sample_config_dict)
        drifted["stray_key"] = 1

        with pytest.raises(ValueError, match="stray_key"):
            SUEWSConfig.from_dict(drifted)

    def test_unknown_nested_key_raises(self, sample_config_dict):
        """Validated raw mappings must reject keys nested models would drop."""
        from copy import deepcopy

        drifted = deepcopy(sample_config_dict)
        drifted["model"]["physics"]["stroage_heat"] = "ohm"

        with pytest.raises(ValueError, match=r"model\.physics\.stroage_heat"):
            SUEWSConfig.from_dict(drifted)

    def test_unknown_key_in_tuple_sites_raises(self, sample_config_dict):
        """Accepted non-list site sequences must use the same strict path."""
        from copy import deepcopy

        drifted = deepcopy(sample_config_dict)
        drifted["sites"][0]["bogus"] = True
        drifted["sites"] = tuple(drifted["sites"])

        with pytest.raises(ValueError, match=r"sites\[gridiv=.*\]\.bogus"):
            SUEWSConfig.from_dict(drifted)

    def test_legacy_key_error_suggests_current_name(self, sample_config_dict):
        """Historical CamelCase spellings should point to the current field."""
        from copy import deepcopy

        drifted = deepcopy(sample_config_dict)
        drifted["model"]["physics"]["WaterUseMethod"] = 1

        with pytest.raises(ValueError, match="renamed to 'water_use'"):
            SUEWSConfig.from_dict(drifted)

    def test_old_control_spelling_refused_with_path(self, sample_config_dict):
        """The loader reads only current names: ``forcing_file`` is refused, not coerced."""
        from copy import deepcopy

        legacy = deepcopy(sample_config_dict)
        forcing = legacy["model"]["control"].pop("forcing")
        legacy["model"]["control"]["forcing_file"] = forcing["file"]

        with pytest.raises(ValueError, match=r"model\.control\.forcing_file"):
            SUEWSConfig.from_dict(legacy)

    def test_explicit_unchecked_path_preserves_bypass(self, sample_config_dict):
        """The named model_construct path remains intentionally unchecked."""
        from copy import deepcopy

        unchecked = deepcopy(sample_config_dict)
        unchecked["model"]["physics"]["totally_bogus_key"] = 42

        config = SUEWSConfig.from_dict(unchecked, use_conditional_validation=False)
        assert config is not None

    def test_internal_bookkeeping_keys_accepted(self, sample_config_dict, tmp_path):
        """The private _yaml_* keys must keep working through from_yaml."""
        path = _write_yaml(tmp_path, sample_config_dict)
        config = SUEWSConfig.from_yaml(str(path))
        assert getattr(config, "_yaml_path", None) == str(path)

    def test_assignment_is_validated(self, sample_config_dict):
        """Direct attribute assignment must be validated, not stored raw."""
        config = SUEWSConfig.from_dict(sample_config_dict)

        with pytest.raises(ValueError):
            config.model.physics.net_radiation = "not_a_method"

        with pytest.raises(ValueError):
            config.sites = "not a list"

        # Valid assignments still coerce and succeed
        config.model.control.tstep = 600
        tstep = config.model.control.tstep
        assert int(tstep.value if hasattr(tstep, "value") else tstep) == 600

    def test_from_dict_runs_completeness_checks_like_yaml(
        self, sample_config_dict, tmp_path
    ):
        """Dict input must hit the same site-completeness checks as YAML.

        gh#1530 review follow-up: the completeness validator was gated on
        ``_yaml_path``, so the in-memory dict path silently skipped checks
        that the same data loaded from a file would fail.
        """
        from copy import deepcopy

        broken = deepcopy(sample_config_dict)
        broken["sites"][0]["properties"]["land_cover"]["grass"].pop("lai")

        path = _write_yaml(tmp_path, broken)
        with pytest.raises(ValueError):
            SUEWSConfig.from_yaml(str(path))

        with pytest.raises(ValueError):
            SUEWSConfig.from_dict(broken)

# ===========================================================================
# to_yaml round-trips -- formerly test_to_yaml_roundtrip.py
# ===========================================================================

@pytest.fixture
def sample_config_path():
    """Return the packaged sample configuration path."""
    return trv_supy_module / "sample_data" / "sample_config.yml"


@pytest.fixture
def sample_config(sample_config_path):
    """Load the packaged sample configuration as a model instance."""
    return SUEWSConfig.from_yaml(str(sample_config_path))


@pytest.mark.cfg
class TestToYamlRoundTrip:
    """Verify to_yaml() preserves state by default and supports clean exports."""

    def test_clean_export_has_no_extra_parameters(self, sample_config):
        """Clean export should not add parameters the data model does not know (#1288)."""
        # ARRANGE
        with tempfile.NamedTemporaryFile(
            encoding="utf-8", suffix=".yml", delete=False, mode="w"
        ) as tmp:
            tmp_path = tmp.name

        # ACT
        sample_config.to_yaml(tmp_path, include_internal=False)

        with open(tmp_path, encoding="utf-8") as f:
            user_data = _load_yaml(f)

        # ASSERT
        assert find_extra_parameters_from_schema(user_data) == []

        # Cleanup
        Path(tmp_path).unlink(missing_ok=True)

    def test_no_private_fields_in_output(self, sample_config):
        """to_yaml() should not include _yaml_path or _auto_generate_annotated."""
        # ARRANGE
        with tempfile.NamedTemporaryFile(
            encoding="utf-8", suffix=".yml", delete=False, mode="w"
        ) as tmp:
            tmp_path = tmp.name

        # ACT
        sample_config.to_yaml(tmp_path)

        with open(tmp_path, encoding="utf-8") as f:
            user_data = _load_yaml(f)

        # ASSERT
        assert "_yaml_path" not in user_data
        assert "_auto_generate_annotated" not in user_data

        Path(tmp_path).unlink(missing_ok=True)

    def test_clean_export_excludes_internal_fields(self, sample_config):
        """to_yaml(include_internal=False) should exclude internal_only fields."""
        # ARRANGE
        with tempfile.NamedTemporaryFile(
            encoding="utf-8", suffix=".yml", delete=False, mode="w"
        ) as tmp:
            tmp_path = tmp.name

        # ACT
        sample_config.to_yaml(tmp_path, include_internal=False)

        with open(tmp_path, encoding="utf-8") as f:
            user_data = _load_yaml(f)

        # ASSERT - sample_config always includes at least one site
        init_states = user_data["sites"][0]["initial_states"]
        for field in (
            "dqndt",
            "dqnsdt",
            "dt_since_start",
            "lenday_id",
            "qn_av",
            "qn_s_av",
            "tair_av",
            "snowfallcum",
            "l_mod",
            "ustar",
            "ra_h",
            "rb",
            "rs",
            "hdd_id",
            "qn_surfs",
            "dqndt_surf",
        ):
            assert field not in init_states, (
                f"Internal field '{field}' should not appear in clean export output"
            )

        # Check model.control internal fields
        control = user_data["model"]["control"]
        assert "diagnose" not in control
        assert "kdownzen" not in control

        Path(tmp_path).unlink(missing_ok=True)

    def test_default_round_trip_preserves_other_internal_fields(self, sample_config):
        """Other internal fields retain their existing YAML round-trip contract."""
        # ARRANGE
        sample_config.model.control.diagnose = 2
        sample_config.model.control.kdownzen = 1
        sample_config.sites[0].initial_states.dqndt = 12.5
        sample_config.sites[0].initial_states.hdd_id.hdd_daily = 7.0

        with tempfile.NamedTemporaryFile(
            encoding="utf-8", suffix=".yml", delete=False, mode="w"
        ) as tmp:
            tmp_path = tmp.name

        # ACT
        sample_config.to_yaml(tmp_path)
        reloaded = SUEWSConfig.from_yaml(tmp_path)

        # ASSERT
        assert reloaded.model.control.diagnose == 2
        assert reloaded.model.control.kdownzen == 1
        assert reloaded.sites[0].initial_states.dqndt == 12.5
        assert reloaded.sites[0].initial_states.hdd_id.hdd_daily == 7.0

        Path(tmp_path).unlink(missing_ok=True)

    def test_refvalue_none_co2_fields_round_trip(self, sample_config, tmp_path):
        """Unused CO2 RefValue fields should not serialise as empty mappings."""
        # ARRANGE
        co2 = sample_config.sites[0].properties.anthropogenic_emissions.co2
        fields = [
            "emission_co2_point_source",
            "emission_factor_co2_fuel",
            "emission_factor_energy_vehicle",
            "type_traffic_rate",
        ]
        for field in fields:
            setattr(co2, field, RefValue(None))

        path_out = tmp_path / "roundtrip.yml"

        # ACT
        sample_config.to_yaml(path_out)
        saved = _load_yaml(path_out.read_text(encoding="utf-8"))
        reloaded = SUEWSConfig.from_yaml(path_out)

        # ASSERT
        saved_co2 = saved["sites"][0]["properties"]["anthropogenic_emissions"]["co2"]
        reloaded_co2 = reloaded.sites[0].properties.anthropogenic_emissions.co2
        for field in fields:
            assert saved_co2[field] == {"value": None}
            assert getattr(reloaded_co2, field).value is None

    def test_refvalue_none_land_cover_co2_fields_round_trip(
        self, sample_config, tmp_path
    ):
        """CO2-related vegetated land-cover fields should share the same contract."""
        # ARRANGE
        land_cover = sample_config.sites[0].properties.land_cover
        surface_types = ["evetr", "dectr", "grass"]
        for surface_type in surface_types:
            surface = getattr(land_cover, surface_type)
            surface.alpha_enh_bioco2 = RefValue(None)

        path_out = tmp_path / "land-cover-roundtrip.yml"

        # ACT
        sample_config.to_yaml(path_out)
        saved = _load_yaml(path_out.read_text(encoding="utf-8"))
        reloaded = SUEWSConfig.from_yaml(path_out)

        # ASSERT
        saved_land_cover = saved["sites"][0]["properties"]["land_cover"]
        reloaded_land_cover = reloaded.sites[0].properties.land_cover
        for surface_type in surface_types:
            assert saved_land_cover[surface_type]["alpha_enh_bioco2"] == {
                "value": None
            }
            assert (
                getattr(reloaded_land_cover, surface_type).alpha_enh_bioco2.value
                is None
            )


PHYSICS = "model.physics"
OTHER_SCHEMES = {
    f"{PHYSICS}.net_radiation": {"spartacus": {"ldown": "air"}},
    f"{PHYSICS}.storage_heat": "ehc",
    f"{PHYSICS}.ehc_surface_coupling": "implicit",
    f"{PHYSICS}.snow": "enabled",
    f"{PHYSICS}.stebbs": {
        "enabled": True,
        "capacitance": "default",
        "setpoint": "scheduled",
    },
}


def _for_engine(config):
    """What the engine is given, without the notes on where it comes from."""
    document = in_plain_numbers(_load_yaml(config_to_engine_yaml(config)))
    return {key: document[key] for key in document if not key.startswith("_yaml")}


@pytest.mark.cfg
@pytest.mark.parametrize(
    "schemes", [{}, OTHER_SCHEMES], ids=["those of the sample", "others"]
)
def test_plain_numbers_make_the_same_configuration(schemes, tmp_path):
    """Most numbers of the sample have a reference; without them nothing changes."""
    document = sample_with(schemes)
    given = SUEWSConfig.from_dict(document)
    plain = SUEWSConfig.from_dict(in_plain_numbers(document))
    plain.to_yaml(tmp_path / "config.yml")
    ways = {
        "loaded": plain,
        "from the file": SUEWSConfig.from_yaml(tmp_path / "config.yml"),
        "from the state table": SUEWSConfig.from_df_state(plain.to_df_state()),
    }
    table, for_engine = given.to_df_state(), _for_engine(given)
    for way, config in ways.items():
        config.validate_for_engine()
        pd.testing.assert_frame_equal(
            config.to_df_state(), table, check_dtype=False, obj=way
        )
        if way != "from the state table":  # It has no place for names and times.
            assert _for_engine(config) == for_engine, way


@pytest.mark.cfg
class TestRefValueSerialisationNoWarnings:
    """gh#1569: serialising a config must not flood serializer warnings.

    ``FlexibleRefValue(T)`` is ``Union[RefValue[T], T]``. Pydantic's union
    serializer only routes a value cleanly to the ``RefValue[T]`` branch when the
    instance carries the matching generic parameter. A bare, unparametrised
    ``RefValue`` (from ``RefValue(value)``) matches neither branch and triggers a
    ``PydanticSerializationUnexpectedValue`` warning per field on dump -- hundreds
    for a config rebuilt from ``df_state``. ``RefValue.__new__`` now
    auto-parametrises bare construction (``RefValue(x)`` -> ``RefValue[type(x)]``)
    so the warnings never arise; nothing is suppressed.
    """

    @staticmethod
    def _serialization_warnings(func):
        """Return the serializer warnings emitted by calling ``func``."""
        with warnings.catch_warnings(record=True) as caught:
            warnings.simplefilter("always")
            func()
        return [
            w
            for w in caught
            if "PydanticSerializationUnexpectedValue" in str(w.message)
            or "serialized value may not be as expected" in str(w.message)
        ]

    def test_bare_construction_is_parametrised(self):
        """``RefValue(x)`` yields ``RefValue[type(x)]`` so unions serialise cleanly."""
        assert type(RefValue(0.4)).__name__ == "RefValue[float]"
        assert type(RefValue(3)).__name__ == "RefValue[int]"
        # value is preserved unchanged
        assert RefValue(0.4).value == pytest.approx(0.4)
        assert RefValue(3).value == 3

    def test_none_construction_stays_bare(self):
        """``RefValue(None)`` has no inferable type, so it stays the bare generic."""
        rv = RefValue(None)
        assert type(rv).__name__ == "RefValue"
        assert rv.value is None

    def test_parametrised_construction_unchanged(self):
        """Explicit ``RefValue[T](x)`` is left exactly as-is."""
        rv = RefValue[float](1.0)
        assert type(rv).__name__ == "RefValue[float]"
        assert rv.value == pytest.approx(1.0)

    @pytest.fixture
    def df_state_config(self, sample_config):
        """A config reconstructed from a ``df_state`` round-trip.

        ``from_df_state`` rebuilds ``RefValue`` fields via bare ``RefValue(value)``
        constructions -- the path that triggered the warning flood before the
        auto-parametrisation fix.
        """
        return SUEWSConfig.from_df_state(sample_config.to_df_state())

    def test_model_dump_emits_no_serialization_warnings(self, df_state_config):
        warns = self._serialization_warnings(
            lambda: df_state_config.model_dump(mode="json")
        )
        assert warns == [], (
            f"model_dump() emitted {len(warns)} serializer warning(s); "
            "expected none (gh#1569)"
        )

    def test_model_dump_json_emits_no_serialization_warnings(self, df_state_config):
        warns = self._serialization_warnings(df_state_config.model_dump_json)
        assert warns == [], (
            f"model_dump_json() emitted {len(warns)} serializer warning(s); "
            "expected none (gh#1569)"
        )

    def test_to_yaml_emits_no_serialization_warnings(self, df_state_config, tmp_path):
        out_path = tmp_path / "gh1569.yml"
        warns = self._serialization_warnings(
            lambda: df_state_config.to_yaml(str(out_path))
        )
        assert warns == [], (
            f"to_yaml() emitted {len(warns)} serializer warning(s); "
            "expected none (gh#1569)"
        )

    def test_df_state_roundtrip_preserves_values(self, df_state_config, tmp_path):
        """The clean dump must still round-trip the data losslessly."""
        # ARRANGE
        out_path = tmp_path / "gh1569-roundtrip.yml"
        before = df_state_config.sites[0].properties.land_cover.paved.sfr.value

        # ACT
        df_state_config.to_yaml(str(out_path))
        reloaded = SUEWSConfig.from_yaml(str(out_path))

        # ASSERT
        after = reloaded.sites[0].properties.land_cover.paved.sfr.value
        assert after == pytest.approx(before)


_GH1095_REF = {"desc": "Site survey", "ID": "survey2024", "DOI": "10.1000/xyz"}


@pytest.mark.cfg
class TestRefValueAssignmentCoercion:
    """gh#1095: assigning to a ``RefValue`` attribute is validated and coerced.

    Assigning a plain dict to ``ref`` used to store the raw dict, so every
    later dump emitted ``PydanticSerializationUnexpectedValue(Expected
    `Reference` ...)``. The same applied to ``value`` on an enum-typed field
    (``laimethod.value = 0`` stored an ``int``). ``RefValue`` now validates
    assignment, so the dict becomes a ``Reference`` and the int an enum member.
    """

    @staticmethod
    def _dump_all(config, tmp_path):
        """Serialise ``config`` every way a user would; serializer warnings raise."""
        out_path = tmp_path / "gh1095.yml"
        with warnings.catch_warnings():
            warnings.filterwarnings(
                "error",
                message=r"(?s).*(PydanticSerializationUnexpectedValue"
                r"|serialized value may not be as expected)",
            )
            config.model_dump()
            config.model_dump(mode="json")
            config.model_dump_json()
            config.to_yaml(str(out_path))
        return out_path

    def test_dict_ref_assignment_is_coerced(self, sample_config):
        lat = sample_config.sites[0].properties.lat
        lat.ref = dict(_GH1095_REF)
        assert isinstance(lat.ref, Reference)
        assert lat.ref.desc == "Site survey"
        assert lat.ref.ID == "survey2024"
        assert lat.ref.DOI == "10.1000/xyz"

    def test_dict_ref_construction_is_coerced(self):
        """Pin: construction already coerced a dict ``ref``; keep it in step."""
        rv = RefValue(51.5, ref={"DOI": "10.1000/xyz"})
        assert isinstance(rv.ref, Reference)
        assert rv.ref.DOI == "10.1000/xyz"

    def test_dict_ref_dumps_without_warnings_and_round_trips(
        self, sample_config, tmp_path
    ):
        sample_config.sites[0].properties.lat.ref = dict(_GH1095_REF)

        out_path = self._dump_all(sample_config, tmp_path)

        reloaded = SUEWSConfig.from_yaml(str(out_path))
        ref = reloaded.sites[0].properties.lat.ref
        assert isinstance(ref, Reference)
        assert ref.model_dump() == _GH1095_REF

    def test_invalid_ref_assignment_raises(self, sample_config):
        with pytest.raises(ValidationError):
            sample_config.sites[0].properties.lat.ref = "not a reference"

    def test_enum_value_assignment_is_coerced(self, sample_config, tmp_path):
        laimethod = sample_config.model.physics.laimethod
        laimethod.value = 0
        assert isinstance(laimethod.value, LAIMethod)

        self._dump_all(sample_config, tmp_path)

    def test_numpy_scalar_value_assignment_becomes_native(self, sample_config):
        lat = sample_config.sites[0].properties.lat
        lat.value = np.float64(52.0)
        assert type(lat.value) is float
        assert lat.value == pytest.approx(52.0)
