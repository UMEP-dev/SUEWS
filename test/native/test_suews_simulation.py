"""Concise test suite for SUEWSSimulation class using sample data."""

from pathlib import Path
import re

from conftest import TIMESTEPS_PER_DAY, load_sample_frames
import numpy as np
import pandas as pd
import pytest

try:
    from importlib.resources import files
except ImportError:
    from importlib_resources import files

import supy._run_rust as run_rust_module
from supy.suews_checkpoint import SUEWSCheckpoint
from supy.suews_output import _copy_on_write_active
import supy.suews_sim as suews_sim_module
from supy.suews_sim import SUEWSSimulation

pytestmark = [pytest.mark.native, pytest.mark.contract("C-API", "C-PARITY")]


class TestInit:
    """Test initialization."""

    @pytest.mark.core
    def test_empty_init(self):
        """Test empty initialization."""
        sim = SUEWSSimulation()
        assert sim.config is None
        assert sim.forcing is None
        assert sim.results is None

    @pytest.mark.core
    def test_yaml_init(self):
        """Test initialization from YAML."""
        yaml_path = files("supy").joinpath("sample_data/sample_config.yml")
        sim = SUEWSSimulation(str(yaml_path))
        assert sim.config is not None
        assert sim._df_state_init is not None

    # The three `from_sample_data` tests below stay on the full shipped
    # sample: the factory's own behaviour is what they assert (its row count,
    # its parity with the sample YAML, its runnability), so a short stand-in
    # would test the stand-in. Every other test in this file that merely
    # needed *a* working simulation now takes `short_sample_sim`.

    @pytest.mark.core
    def test_from_sample_data(self):
        """Test initialization from sample data factory method."""
        sim = SUEWSSimulation.from_sample_data()
        assert sim._df_state_init is not None
        assert sim._df_forcing is not None
        # Check structure without hardcoding exact column counts (fragile as model evolves)
        assert sim._df_state_init.shape[0] == 1  # One site
        assert sim._df_state_init.shape[1] > 1000  # Many parameters (sanity check)
        assert sim._df_forcing.shape[0] == 105408  # Expected timesteps
        assert sim._df_forcing.shape[1] > 20  # Expected forcing variables

    def test_from_sample_data_matches_sample_yaml(self):
        """Test that the factory loads the canonical sample YAML data."""
        sim = SUEWSSimulation.from_sample_data()
        yaml_path = files("supy").joinpath("sample_data/sample_config.yml")
        direct = SUEWSSimulation(str(yaml_path))

        # Should have same shapes
        assert sim._df_state_init.shape == direct._df_state_init.shape
        assert sim._df_forcing.shape == direct._df_forcing.shape

    @pytest.mark.core
    def test_from_sample_data_can_run(self):
        """Test that simulation created from sample data can run successfully."""
        sim = SUEWSSimulation.from_sample_data()

        # Run with first 24 timesteps (2 hours)
        results = sim.run(end_date=sim._df_forcing.index[23])

        assert results is not None
        assert len(results) == 24
        assert sim._run_completed is True


class TestConfig:
    """Test configuration updates."""

    pytestmark = pytest.mark.cfg

    def test_update_config_yaml(self):
        """Test updating config from another YAML file."""
        # Create initial simulation
        sim = SUEWSSimulation()
        assert sim.config is None

        # Update with YAML config
        yaml_path = files("supy").joinpath("sample_data/sample_config.yml")
        sim.update_config(str(yaml_path))

        assert sim.config is not None
        assert sim._df_state_init is not None
        assert len(sim._df_state_init) > 0

    def test_invalid_config_path(self):
        """Test invalid config path."""
        with pytest.raises(FileNotFoundError):
            SUEWSSimulation("nonexistent.yml")

    def test_update_config_nested_dict(self):
        """Test nested dictionary update preserves Pydantic models (regression test for #756)."""
        # Initialize with YAML config
        yaml_path = files("supy").joinpath("sample_data/sample_config.yml")
        sim = SUEWSSimulation(str(yaml_path))

        # Update with nested dictionary (the problematic case from documentation)
        sim.update_config({"model": {"control": {"tstep": 600}}})

        # Verify the update worked
        assert sim.config.model.control.tstep == 600

        # Critical: verify control is still a Pydantic model, not a dict
        assert hasattr(sim.config.model.control, "__dict__")
        assert not isinstance(sim.config.model.control, dict)

        # Verify other attributes on control are preserved
        assert hasattr(sim.config.model.control, "forcing")
        assert hasattr(sim.config.model.control.forcing, "file")
        assert hasattr(sim.config.model.control, "diagnose")

    def test_update_config_deeply_nested_dict(self):
        """Test deeply nested updates work with arbitrary depth."""
        yaml_path = files("supy").joinpath("sample_data/sample_config.yml")
        sim = SUEWSSimulation(str(yaml_path))

        # Test multi-level nested update
        sim.update_config({"model": {"control": {"tstep": 900, "diagnose": 1}}})

        assert sim.config.model.control.tstep == 900
        assert sim.config.model.control.diagnose == 1

        # Verify model.control is still a proper object
        assert hasattr(sim.config.model.control, "__dict__")

    def test_update_config_in_sites_length_1(self):
        """Test changes in the sites parameters with only one site."""
        yaml_path = files("supy").joinpath("sample_data/sample_config.yml")
        sim = SUEWSSimulation(str(yaml_path))

        # Test multi-level nested update
        sim.update_config({"sites": {"name": "test"}})

        assert sim.config.sites[0].name == "test"

        # Verify sites is still a proper object
        assert hasattr(sim.config.sites[0], "__dict__")

    def test_update_config_in_sites_name(self):
        """Test changes in the sites parameters with only one site."""
        yaml_path = files("supy").joinpath("sample_data/sample_config.yml")
        sim = SUEWSSimulation(str(yaml_path))

        # Test multi-level nested update
        sim.update_config({"sites": {"KCL": {"name": "test"}}})
        changed_site = next(
            (item for item in sim.config.sites if item.name == "test"), None
        )

        assert changed_site.name == "test"

        # Verify sites is still a proper object
        assert hasattr(changed_site, "__dict__")

    def test_update_config_in_sites_index(self):
        """Test changes in the sites parameters with only one site."""
        yaml_path = files("supy").joinpath("sample_data/sample_config.yml")
        sim = SUEWSSimulation(str(yaml_path))

        # Test multi-level nested update
        sim.update_config({"sites": {0: {"name": "test"}}})

        assert sim.config.sites[0].name == "test"

        # Verify sites is still a proper object
        assert hasattr(sim.config.sites[0], "__dict__")


class TestConfigSitesUpdate:
    """Test site-specific configuration updates with enhanced coverage.

    This test class provides comprehensive coverage for the three site access patterns:
    1. Single-site shorthand (no key)
    2. Site name lookup (string key)
    3. Site index access (integer key)

    Tests cover both shallow and deeply nested updates to ensure robust behaviour.
    """

    @pytest.fixture
    def sim_single_site(self):
        """Fixture providing a simulation with single site (KCL)."""
        yaml_path = files("supy").joinpath("sample_data/sample_config.yml")
        return SUEWSSimulation(str(yaml_path))

    @pytest.fixture
    def sim_multi_site(self, sim_single_site, tmp_path):
        """Fixture providing a simulation with multiple sites.

        Creates a temporary config with two sites for testing multi-site scenarios.
        """
        # Add a second site programmatically
        import copy

        site2 = copy.deepcopy(sim_single_site.config.sites[0])
        site2.name = "Swindon"
        sim_single_site.config.sites.append(site2)
        return sim_single_site

    # ===== Test 1: Single-site shorthand access =====
    def test_single_site_shorthand_shallow(self, sim_single_site):
        """Test updating top-level site attribute using single-site shorthand."""
        sim_single_site.update_config({"sites": {"name": "NewName"}})
        assert sim_single_site.config.sites[0].name == "NewName"

    def test_single_site_shorthand_deep_nested(self, sim_single_site):
        """Test updating deeply nested site attribute using single-site shorthand."""
        original_lat = sim_single_site.config.sites[0].properties.lat.value

        sim_single_site.update_config({
            "sites": {"properties": {"lat": {"value": 52.5}}}
        })

        assert sim_single_site.config.sites[0].properties.lat.value == 52.5
        assert sim_single_site.config.sites[0].properties.lat.value != original_lat
        # Verify other properties unchanged
        assert hasattr(sim_single_site.config.sites[0].properties, "lng")

    def test_single_site_shorthand_multiple_attrs(self, sim_single_site):
        """Test updating multiple attributes at once using single-site shorthand."""
        sim_single_site.update_config({"sites": {"name": "UpdatedSite", "gridiv": 2}})

        assert sim_single_site.config.sites[0].name == "UpdatedSite"
        assert sim_single_site.config.sites[0].gridiv == 2

    # ===== Test 2: Site name lookup =====
    def test_site_name_shallow(self, sim_single_site):
        """Test updating top-level site attribute by site name."""
        sim_single_site.update_config({
            "sites": {"KCL": {"name": "KingsCollegeLondon"}}
        })
        assert sim_single_site.config.sites[0].name == "KingsCollegeLondon"

    def test_site_name_deep_nested(self, sim_single_site):
        """Test updating deeply nested site attribute by site name."""
        sim_single_site.update_config({
            "sites": {
                "KCL": {
                    "properties": {"lat": {"value": 51.52}, "lng": {"value": -0.13}}
                }
            }
        })

        assert sim_single_site.config.sites[0].properties.lat.value == 51.52
        assert sim_single_site.config.sites[0].properties.lng.value == -0.13

    def test_site_name_nonexistent_multi_sites(self, sim_multi_site):
        """Test that a non-matching site name raises when multiple sites exist.

        Changed in gh#1530: previously the unmatched name was silently
        skipped, turning a misspelled site target into a no-op. Strict
        dict updates now raise so the typo is caught. (Ambiguous
        single-site shorthand keys remain a skip-with-warning - see
        test_single_site_shorthand_fails_gracefully_multi_site.)
        """
        with pytest.raises(ValueError, match="NonExistent"):
            sim_multi_site.update_config({
                "sites": {"NonExistent": {"name": "ShouldNotApply"}}
            })

    def test_site_name_multi_site_selective(self, sim_multi_site):
        """Test updating only one site by name when multiple sites exist."""
        sim_multi_site.update_config({"sites": {"Swindon": {"gridiv": 5}}})

        # Only second site should be updated
        assert sim_multi_site.config.sites[0].gridiv == 1  # unchanged
        assert sim_multi_site.config.sites[1].gridiv == 5  # updated

    # ===== Test 3: Site index access =====
    def test_site_index_shallow(self, sim_single_site):
        """Test updating top-level site attribute by integer index."""
        sim_single_site.update_config({"sites": {0: {"name": "IndexedName"}}})
        assert sim_single_site.config.sites[0].name == "IndexedName"

    def test_site_index_deep_nested(self, sim_single_site):
        """Test updating deeply nested site attribute by integer index."""
        sim_single_site.update_config({
            "sites": {0: {"properties": {"alt": {"value": 25.0}}}}
        })

        assert sim_single_site.config.sites[0].properties.alt.value == 25.0

    def test_site_index_multi_site_selective(self, sim_multi_site):
        """Test updating specific site by index when multiple sites exist."""
        sim_multi_site.update_config({"sites": {1: {"name": "Site2Updated"}}})

        # Only second site should be updated
        assert sim_multi_site.config.sites[0].name == "KCL"  # unchanged
        assert sim_multi_site.config.sites[1].name == "Site2Updated"  # updated

    # ===== Test 4: Type preservation and structure integrity =====
    def test_site_update_preserves_pydantic_models(self, sim_single_site):
        """Test that site updates preserve Pydantic model structure."""
        sim_single_site.update_config({"sites": {0: {"name": "Test"}}})

        # Site should still be a proper Pydantic model, not a dict
        assert hasattr(sim_single_site.config.sites[0], "__dict__")
        assert not isinstance(sim_single_site.config.sites[0], dict)

        # Other attributes should be preserved
        assert hasattr(sim_single_site.config.sites[0], "properties")
        assert hasattr(sim_single_site.config.sites[0], "gridiv")

    def test_site_update_preserves_nested_models(self, sim_single_site):
        """Test that nested structure remains intact after partial update."""
        sim_single_site.update_config({
            "sites": {0: {"properties": {"lat": {"value": 50.0}}}}
        })

        # Properties should still be a model, not replaced by dict
        assert hasattr(sim_single_site.config.sites[0].properties, "__dict__")
        # Other nested properties should be preserved
        assert hasattr(sim_single_site.config.sites[0].properties, "lng")
        assert hasattr(sim_single_site.config.sites[0].properties, "alt")

    # ===== Test 5: Edge cases and robustness =====
    @pytest.mark.parametrize(
        "access_method,update_dict",
        [
            ("shorthand", {"sites": {"name": "A"}}),
            ("name", {"sites": {"KCL": {"name": "B"}}}),
            ("index", {"sites": {0: {"name": "C"}}}),
        ],
    )
    def test_all_access_methods_equivalent_single_site(
        self, sim_single_site, access_method, update_dict
    ):
        """Test that all three access methods work for single-site configs."""
        # Should not raise any exception
        sim_single_site.update_config(update_dict)
        assert sim_single_site.config.sites[0].name in ["A", "B", "C"]

    def test_single_site_shorthand_fails_gracefully_multi_site(self, sim_multi_site):
        """Test that single-site shorthand is safely ignored with multiple sites.

        When multiple sites exist and shorthand syntax is used (e.g., {"name": "value"}
        without site key), the update should be skipped rather than applied ambiguously.
        This prevents accidental updates to the wrong site.
        """
        # Record original names
        original_name_site0 = sim_multi_site.config.sites[0].name
        original_name_site1 = sim_multi_site.config.sites[1].name

        # Shorthand syntax with multiple sites - should be skipped
        sim_multi_site.update_config({"sites": {"name": "AmbiguousName"}})

        # ASSERTION: Both sites should remain unchanged (shorthand skipped)
        # Rationale: With multiple sites, shorthand is ambiguous and should not apply
        assert sim_multi_site.config.sites[0].name == original_name_site0, (
            "Site 0 name should not change when shorthand used with multiple sites"
        )
        assert sim_multi_site.config.sites[1].name == original_name_site1, (
            "Site 1 name should not change when shorthand used with multiple sites"
        )

    def test_nonexistent_site_name_single_site_fallback(self, sim_single_site):
        """Test fallback behaviour when site name doesn't match but only one site exists.

        This is the edge case where:
        1. User provides site name that doesn't match
        2. Only one site exists
        3. Implementation should fall back to updating that single site

        **CRITICAL BUG:** Line 148 uses `value` instead of `site_value`,
        which will fail to update because it tries to set wrong attribute names.
        """
        original_gridiv = sim_single_site.config.sites[0].gridiv

        # Provide non-existent site name with single site
        # Should fall back to updating the only available site
        sim_single_site.update_config({"sites": {"NonExistentSite": {"gridiv": 99}}})

        # The fallback should work correctly
        # If line 148 bug exists, gridiv will still be original value
        assert sim_single_site.config.sites[0].gridiv == 99, (
            "Bug detected: Single-site fallback not working (line 148 uses 'value' instead of 'site_value')"
        )


class TestConfigFromDict:
    """Regression tests for gh#1530: dict configs must use validated construction.

    ``SUEWSSimulation(config=dict)`` and ``update_config(dict)`` must route
    through the validated ``SUEWSConfig`` path rather than mutating model
    internals by hand, so enum coercion, RefValue wrapping, and range checks
    all apply to dict input exactly as they do to YAML files.
    """

    pytestmark = pytest.mark.cfg

    @pytest.fixture
    def sample_config_dict(self):
        """Full configuration dict, as a user would get from yaml.safe_load."""
        import yaml

        yaml_path = files("supy").joinpath("sample_data/sample_config.yml")
        return yaml.safe_load(yaml_path.read_text(encoding="utf-8"))

    @pytest.fixture
    def sim_from_yaml(self):
        """Simulation loaded from the bundled sample YAML."""
        yaml_path = files("supy").joinpath("sample_data/sample_config.yml")
        return SUEWSSimulation(str(yaml_path))

    def test_init_from_full_config_dict(self, sample_config_dict):
        """Constructor must accept a full YAML-shaped dict (gh#1530)."""
        sim = SUEWSSimulation(sample_config_dict)

        assert sim.config is not None
        assert sim._df_state_init is not None
        assert len(sim.config.sites) == 1

    def test_full_dict_equivalent_to_yaml(self, sample_config_dict, sim_from_yaml):
        """Dict and YAML construction must produce the same initial state."""
        sim_dict = SUEWSSimulation(sample_config_dict)

        pd.testing.assert_frame_equal(
            sim_dict._df_state_init,
            sim_from_yaml._df_state_init,
            check_dtype=False,
        )

    def test_update_config_full_dict_on_empty_sim(self, sample_config_dict):
        """update_config with a full dict must work without a prior config."""
        sim = SUEWSSimulation()
        sim.update_config(sample_config_dict)

        assert sim.config is not None
        assert sim._df_state_init is not None

    def test_update_config_named_enum_revalidated(self, sim_from_yaml):
        """A named option must be coerced to its enum; a raw code is refused."""
        from supy.data_model import RefValue
        from supy.data_model.core.model import NetRadiationMethod

        with pytest.raises(ValueError, match="net_radiation"):
            sim_from_yaml.update_config({"model": {"physics": {"net_radiation": 1}}})
        sim_from_yaml.update_config({
            "model": {"physics": {"net_radiation": {"narp": {"ldown": "observed"}}}}
        })

        nr = sim_from_yaml.config.model.physics.net_radiation
        inner = nr.value if isinstance(nr, RefValue) else nr
        assert isinstance(inner, NetRadiationMethod), (
            f"Expected validated enum, got {type(inner).__name__}: {inner!r}"
        )
        assert int(inner) == 1
        # State regeneration must still work after the update
        assert sim_from_yaml._df_state_init is not None

    def test_update_config_refvalue_enum_dict(self, sim_from_yaml):
        """A RefValue-style {'value': N} enum update must coerce to the enum."""
        from supy.data_model import RefValue
        from supy.data_model.core.model import NetRadiationMethod

        sim_from_yaml.update_config({
            "model": {"physics": {"net_radiation": {"narp": {"ldown": "air"}}}}
        })

        nr = sim_from_yaml.config.model.physics.net_radiation
        inner = nr.value if isinstance(nr, RefValue) else nr
        assert isinstance(inner, NetRadiationMethod), (
            f"Expected validated enum, got {type(inner).__name__}: {inner!r}"
        )
        assert int(inner) == 3

    def test_update_config_sites_as_list(self, sim_from_yaml):
        """A plain list for sites must replace the sites list (gh#1530 comment)."""
        site_dict = sim_from_yaml.config.sites[0].model_dump(
            exclude_none=True, mode="json"
        )
        site_dict["name"] = "ReplacedSite"

        sim_from_yaml.update_config({"sites": [site_dict]})

        assert len(sim_from_yaml.config.sites) == 1
        assert sim_from_yaml.config.sites[0].name == "ReplacedSite"

    def test_update_config_plain_list_field(self, sim_from_yaml):
        """List-valued fields other than sites must be updatable."""
        sim_from_yaml.update_config({
            "model": {"control": {"output": {"groups": ["SUEWS", "DailyState"]}}}
        })

        groups = sim_from_yaml.config.model.control.output.groups
        assert list(groups) == ["SUEWS", "DailyState"]

    def test_update_config_unknown_key_raises(self, sim_from_yaml):
        """Unknown keys in an update dict must raise, not vanish silently."""
        with pytest.raises((ValueError, KeyError)):
            sim_from_yaml.update_config({
                "model": {"physics": {"nonexistent_param": 1}}
            })

    def test_partial_update_on_sparse_yaml_config(self, tmp_path):
        """A trivial update on a sparse YAML config must not raise.

        gh#1530 review follow-up: the merge path snapshotted the full
        config dump (with materialised default land-cover surfaces) as
        the raw-YAML record, so the site-completeness validator treated
        pydantic defaults as user-declared and raised unrelated errors
        for updates like a timestep change. The original raw YAML must
        be preserved through merge-then-revalidate.
        """
        import yaml

        sparse = {
            "name": "sparse",
            "model": {"control": {"tstep": 300}},
            "sites": [
                {
                    "name": "s1",
                    "gridiv": 1,
                    "properties": {
                        "lat": 51.5,
                        "lng": 0.1,
                        "alt": 40.0,
                        "timezone": 0,
                        "surfacearea": 100.0,
                        "z": 49.0,
                        "z0m_in": 1.9,
                        "zdm_in": 14.2,
                        "pipecapacity": 100.0,
                        "runofftowater": 0.1,
                    },
                }
            ],
        }
        path = tmp_path / "sparse.yml"
        path.write_text(yaml.safe_dump(sparse, sort_keys=False), encoding="utf-8")

        sim = SUEWSSimulation(str(path))
        sim.update_config({"model": {"control": {"tstep": 600}}})

        tstep = sim.config.model.control.tstep
        assert int(tstep.value if hasattr(tstep, "value") else tstep) == 600

    @pytest.mark.parametrize(
        "update, old_key",
        [
            ({"model": {"physics": {"stabilitymethod": 3}}}, "model.physics.stabilitymethod"),
            ({"model": {"control": {"output_file": {"freq": 1800}}}}, "model.control.output_file"),
            ({"model": {"control": {"forcing_file": "new_forcing.txt"}}}, "model.control.forcing_file"),
        ],
    )
    def test_update_config_refuses_old_names(self, sim_from_yaml, update, old_key):
        """Partial updates read only current names, as the full YAML/dict path does (gh#1530)."""
        with pytest.raises(ValueError, match=re.escape(old_key)):
            sim_from_yaml.update_config(update)

    def test_update_config_unknown_site_name_multi_site_raises(self, sim_from_yaml):
        """A typo'd site name must raise when multiple sites exist.

        gh#1530 review follow-up: silently skipping an unmatched site name
        makes a misspelled target a no-op exactly where selecting the
        wrong site is most likely. (Ambiguous single-site shorthand with
        multiple sites stays a skip-with-warning - pinned behaviour.)
        """
        import copy

        site2 = copy.deepcopy(sim_from_yaml.config.sites[0])
        site2.name = "Swindon"
        sim_from_yaml.config.sites.append(site2)

        with pytest.raises(ValueError, match="TypoSite"):
            sim_from_yaml.update_config({"sites": {"TypoSite": {"gridiv": 9}}})

    def test_init_from_full_dict_auto_loads_forcing(self, sample_config_dict):
        """Full-dict init must auto-load resolvable forcing like YAML init.

        gh#1530 review follow-up: the dict branch never called
        _try_load_forcing_from_config, so a dict with an absolute (or
        cwd-resolvable) forcing path left forcing empty while the same
        data via a YAML file auto-loaded it.
        """
        forcing_abs = files("supy").joinpath("sample_data/Kc_2012_data_60.txt")
        cfg = dict(sample_config_dict)
        cfg["model"]["control"]["forcing"]["file"] = str(forcing_abs)

        sim = SUEWSSimulation(cfg)

        assert sim._df_forcing is not None
        assert len(sim._df_forcing) > 0

    def test_run_says_why_the_declared_forcing_did_not_load(self, sample_config_dict):
        """The run error carries the load reason, not only that forcing is absent."""
        cfg = dict(sample_config_dict)
        cfg["model"]["control"]["forcing"]["file"] = "nonexistent.txt"
        with pytest.warns(UserWarning, match="Could not load forcing"):
            sim = SUEWSSimulation(cfg)

        with pytest.raises(RuntimeError, match="Forcing path not found"):
            sim.run()

    def test_update_config_refvalue_ref_only_patch(self, tmp_path):
        """A ref-only patch must keep the field's current value.

        gh#1530 review follow-up: when the current form of a field is a
        bare scalar (or the base dump lacks the key), a metadata-only
        patch like {'ref': {...}} produced a value-less RefValue dict
        and failed validation; the merge must seed the current value.
        """
        import yaml

        sparse = {
            "name": "sparse",
            "model": {"control": {"tstep": 300}},
            "sites": [
                {
                    "name": "s1",
                    "gridiv": 1,
                    "properties": {
                        "lat": 51.5,
                        "lng": 0.1,
                        "alt": 40.0,
                        "timezone": 0,
                        "surfacearea": 100.0,
                        "z": 49.0,
                        "z0m_in": 1.9,
                        "zdm_in": 14.2,
                        "pipecapacity": 100.0,
                        "runofftowater": 0.1,
                    },
                }
            ],
        }
        path = tmp_path / "sparse.yml"
        path.write_text(yaml.safe_dump(sparse, sort_keys=False), encoding="utf-8")
        sim = SUEWSSimulation(str(path))

        sim.update_config({
            "model": {"control": {"tstep": {"ref": {"desc": "site doc"}}}}
        })

        tstep = sim.config.model.control.tstep
        assert int(tstep.value if hasattr(tstep, "value") else tstep) == 300
        assert getattr(tstep, "ref", None) is not None

    def test_update_config_refvalue_tstep_with_output_freq(self, sim_from_yaml):
        """RefValue-style tstep updates must work with output.freq set.

        gh#1530 review follow-up: validate_model_output_config computed
        ``freq % tstep`` without unwrapping a RefValue-wrapped tstep,
        so a documented RefValue patch raised TypeError-as-schema-drift
        whenever an output frequency was configured.
        """
        sim_from_yaml.update_config({"model": {"control": {"output": {"freq": 3600}}}})
        sim_from_yaml.update_config({
            "model": {"control": {"tstep": {"value": 300, "ref": {"desc": "doc"}}}}
        })

        tstep = sim_from_yaml.config.model.control.tstep
        assert int(tstep.value if hasattr(tstep, "value") else tstep) == 300

    def test_partial_dict_without_existing_config_raises_clearly(self):
        """A partial dict with no base config must raise an informative error.

        Previously this produced a cryptic downstream failure
        (``No objects to concatenate``) from ``to_df_state`` on a site-less
        default config (gh#1530 comment).
        """
        sim = SUEWSSimulation()
        with pytest.raises(ValueError, match="site"):
            sim.update_config({"model": {"control": {"tstep": 600}}})


class TestForcing:
    """Test forcing data loading."""

    def test_dataframe_forcing(self):
        """Test loading forcing from DataFrame."""
        _, df_forcing = load_sample_frames()
        sim = SUEWSSimulation()
        sim.update_forcing(df_forcing.iloc[:24])  # 2 hours only
        assert len(sim.forcing) == 24

    def test_invalid_forcing_path(self):
        """Test invalid forcing path."""
        sim = SUEWSSimulation()
        with pytest.raises(FileNotFoundError):
            sim.update_forcing("nonexistent.txt")


class TestRun:
    """Test simulation execution."""

    @staticmethod
    def _multi_site_config(sample_config_loaded):
        """Return a sample config with two distinct grids."""
        config = sample_config_loaded.model_copy(deep=True)
        site2 = config.sites[0].model_copy(deep=True)
        site2.gridiv = 2
        site2.name = "Grid 2"
        config.sites.append(site2)
        return config

    @staticmethod
    def _fake_output_for_config(config, df_forcing):
        """Return a minimal multi-grid output frame for chunking tests."""
        list_df_output = []
        for site in config.sites:
            grid_id = run_rust_module._normalise_grid_id(site.gridiv)
            index = pd.MultiIndex.from_product(
                [[grid_id], df_forcing.index],
                names=["grid", "datetime"],
            )
            list_df_output.append(pd.DataFrame({"QH": 0.0}, index=index))
        return pd.concat(list_df_output)

    @staticmethod
    def _sim_for_mocked_run(sample_config_loaded, sample_data_loaded):
        """Build an isolated two-step simulation without reloading sample files."""
        sample_state, sample_forcing = sample_data_loaded
        sim = SUEWSSimulation()
        sim._config = sample_config_loaded.model_copy(deep=True)
        sim._df_state_init = sample_state.copy()
        sim._df_forcing = sample_forcing.iloc[:2].copy()
        # Two rows do not cover the sample year the YAML requests; run
        # over the loaded forcing so the mocked bridge call is reached.
        sim._config.model.control.start_time = None
        sim._config.model.control.end_time = None
        return sim

    @staticmethod
    def _patch_run_suews_rust_chunked(monkeypatch):
        """Patch the Rust runner and return captured parallelism kwargs."""
        captured = {}

        def fake_check_rust_available():
            return object()

        def fake_check_forcing(*args, **kwargs):
            return []

        def fake_run_suews_rust_chunked(
            config,
            df_forcing,
            chunk_day,
            serial_mode=False,
            max_workers=None,
            initial_state_json_by_grid=None,
        ):
            captured["serial_mode"] = serial_mode
            captured["max_workers"] = max_workers
            captured["initial_state_json_by_grid"] = initial_state_json_by_grid
            return (
                pd.DataFrame(index=df_forcing.index),
                None,
                run_rust_module.KernelWarningLog(),
            )

        monkeypatch.setattr(
            suews_sim_module, "_check_rust_available", fake_check_rust_available
        )
        monkeypatch.setattr(suews_sim_module, "check_forcing", fake_check_forcing)
        monkeypatch.setattr(
            suews_sim_module,
            "run_suews_rust_chunked",
            fake_run_suews_rust_chunked,
        )
        return captured

    def test_run_n_jobs_defaults_to_rayon_default(
        self,
        monkeypatch,
        sample_config_loaded,
        sample_data_loaded,
    ):
        """Test default n_jobs preserves uncapped parallel execution."""
        sim = self._sim_for_mocked_run(sample_config_loaded, sample_data_loaded)
        captured = self._patch_run_suews_rust_chunked(monkeypatch)

        sim.run()

        assert captured["serial_mode"] is False
        assert captured["max_workers"] is None

    def test_run_n_jobs_one_forces_serial(
        self,
        monkeypatch,
        sample_config_loaded,
        sample_data_loaded,
    ):
        """Test n_jobs=1 disables the multi-grid Rayon path."""
        sim = self._sim_for_mocked_run(sample_config_loaded, sample_data_loaded)
        captured = self._patch_run_suews_rust_chunked(monkeypatch)

        sim.run(n_jobs=1)

        assert captured["serial_mode"] is True
        assert captured["max_workers"] == 1

    def test_run_n_jobs_positive_caps_workers(
        self,
        monkeypatch,
        sample_config_loaded,
        sample_data_loaded,
    ):
        """Test positive n_jobs reaches the Rust bridge as max_workers."""
        sim = self._sim_for_mocked_run(sample_config_loaded, sample_data_loaded)
        captured = self._patch_run_suews_rust_chunked(monkeypatch)

        sim.run(n_jobs=3)

        assert captured["serial_mode"] is False
        assert captured["max_workers"] == 3

    @pytest.mark.parametrize("n_jobs", [True, False, 0, -2, 1.5, "2"])
    def test_run_n_jobs_rejects_invalid_values(self, n_jobs):
        """Test n_jobs validation rejects ambiguous worker controls."""
        sim = SUEWSSimulation()

        with pytest.raises(ValueError, match="n_jobs must be"):
            sim.run(n_jobs=n_jobs)

    def test_chunked_run_forwards_worker_cap_per_chunk(
        self,
        monkeypatch,
        sample_config_loaded,
        sample_data_loaded,
    ):
        """Test chunked multi-grid runs keep n_jobs after the first chunk."""
        config = self._multi_site_config(sample_config_loaded)
        _, sample_forcing = sample_data_loaded
        df_forcing = sample_forcing.iloc[: TIMESTEPS_PER_DAY + 1].copy()
        calls = []

        class FakeRustModule:
            def run_suews_multi_into(
                self,
                list_config_jsons,
                forcing_block,
                len_forcing,
                list_out_data,
                list_out_datetime,
                list_state_jsons,
                max_workers,
            ):
                calls.append((len_forcing, list_state_jsons, max_workers))
                return [
                    (idx, f"state-{idx}", len_forcing, None)
                    for idx in range(len(list_config_jsons))
                ]

        def fake_frame_from_output_store(
            ar_data, ar_datetime, list_grid_ids, columns=None
        ):
            index = pd.MultiIndex.from_product(
                [list_grid_ids, df_forcing.index],
                names=["grid", "datetime"],
            )
            return pd.DataFrame({"QH": 0.0}, index=index)

        monkeypatch.setattr(
            run_rust_module, "_check_rust_available", lambda: FakeRustModule()
        )
        monkeypatch.setattr(
            run_rust_module, "_validate_output_layout", lambda rust_module: None
        )
        monkeypatch.setattr(
            run_rust_module,
            "_frame_from_output_store",
            fake_frame_from_output_store,
        )

        run_rust_module.run_suews_rust_chunked(
            config=config,
            df_forcing=df_forcing,
            chunk_day=1,
            serial_mode=False,
            max_workers=3,
        )

        assert calls == [
            (TIMESTEPS_PER_DAY, None, 3),
            (1, ["state-0", "state-1"], 3),
        ]

    def test_checkpointed_run_forwards_worker_cap(
        self,
        monkeypatch,
        sample_config_loaded,
        sample_data_loaded,
    ):
        """Test resumed multi-grid runs keep n_jobs on the first chunk."""
        config = self._multi_site_config(sample_config_loaded)
        _, sample_forcing = sample_data_loaded
        df_forcing = sample_forcing.iloc[:2].copy()
        calls = []

        def fail_run_suews_rust_multi(*args, **kwargs):
            raise AssertionError("checkpointed runs should use the state-aware path")

        def fake_run_suews_rust_multi_with_state(
            config,
            df_forcing,
            dict_state_json_by_grid,
            serial_mode=False,
            max_workers=None,
        ):
            calls.append(("state", serial_mode, max_workers))
            assert sorted(dict_state_json_by_grid) == [1, 2]
            return (
                self._fake_output_for_config(config, df_forcing),
                dict_state_json_by_grid,
                run_rust_module.KernelWarningLog(),
            )

        monkeypatch.setattr(
            run_rust_module, "run_suews_rust_multi", fail_run_suews_rust_multi
        )
        monkeypatch.setattr(
            run_rust_module,
            "run_suews_rust_multi_with_state",
            fake_run_suews_rust_multi_with_state,
        )

        run_rust_module.run_suews_rust_chunked(
            config=config,
            df_forcing=df_forcing,
            chunk_day=3660,
            serial_mode=False,
            max_workers=4,
            initial_state_json_by_grid={1: "state-1", 2: "state-2"},
        )

        assert calls == [("state", False, 4)]

    def test_multi_with_state_passes_worker_cap_to_rust(
        self,
        monkeypatch,
        sample_config_loaded,
        sample_data_loaded,
    ):
        """Test state-aware multi-grid wrapper forwards max_workers."""
        config = self._multi_site_config(sample_config_loaded)
        _, sample_forcing = sample_data_loaded
        df_forcing = sample_forcing.iloc[:2].copy()
        captured = {}

        class FakeRustModule:
            def run_suews_multi_into(
                self,
                list_config_jsons,
                forcing_block,
                len_forcing,
                list_out_data,
                list_out_datetime,
                list_state_jsons,
                max_workers,
            ):
                captured["n_config"] = len(list_config_jsons)
                captured["len_forcing"] = len_forcing
                captured["list_state_jsons"] = list_state_jsons
                captured["max_workers"] = max_workers
                return [
                    (idx, f"new-state-{idx}", len_forcing, None)
                    for idx in range(len(list_config_jsons))
                ]

        def fake_frame_from_output_store(
            ar_data, ar_datetime, list_grid_ids, columns=None
        ):
            index = pd.MultiIndex.from_product(
                [list_grid_ids, df_forcing.index],
                names=["grid", "datetime"],
            )
            return pd.DataFrame({"QH": 0.0}, index=index)

        monkeypatch.setattr(
            run_rust_module, "_check_rust_available", lambda: FakeRustModule()
        )
        monkeypatch.setattr(
            run_rust_module, "_validate_output_layout", lambda rust_module: None
        )
        monkeypatch.setattr(
            run_rust_module,
            "_frame_from_output_store",
            fake_frame_from_output_store,
        )

        _, dict_state_json, _ = run_rust_module.run_suews_rust_multi_with_state(
            config=config,
            df_forcing=df_forcing,
            dict_state_json_by_grid={1: "state-1", 2: "state-2"},
            max_workers=5,
        )

        assert captured == {
            "n_config": 2,
            "len_forcing": 2,
            "list_state_jsons": ["state-1", "state-2"],
            "max_workers": 5,
        }
        assert dict_state_json == {1: "new-state-0", 2: "new-state-1"}

    def test_basic_run(self):
        """Test basic simulation run."""
        df_state, df_forcing = load_sample_frames()
        sim = SUEWSSimulation()
        sim._df_state_init = df_state
        sim.update_forcing(df_forcing.iloc[:24])  # 2 hours

        output = sim.run()
        assert output is not None
        assert len(output.df) > 0
        assert "QH" in output.df.columns.get_level_values("var")

    def test_run_without_forcing(self):
        """Test run fails without forcing."""
        sim = SUEWSSimulation()
        sim._df_state_init, _ = load_sample_frames()

        with pytest.raises(RuntimeError, match="No forcing"):
            sim.run()

    def test_run_respects_config_date_range(self, short_sample_sim):
        """Test that config start_time/end_time filters the model run period (GH-996)."""
        # A month of forcing is ample: the contract is that the config narrows
        # the run to one day of it, whatever the file holds.
        sim = short_sample_sim()

        # Note the full forcing range and resolution
        full_forcing_start = sim._df_forcing.index.min()
        full_forcing_len = len(sim._df_forcing)

        # Determine the forcing timestep resolution (in minutes)
        timestep_minutes = (
            sim._df_forcing.index[1] - sim._df_forcing.index[0]
        ).total_seconds() / 60

        # Calculate expected timesteps for one day based on actual resolution
        # (24 hours * 60 minutes / timestep_minutes)
        expected_timesteps_per_day = int(24 * 60 / timestep_minutes)

        # Set a narrow date range via config (just first day of forcing)
        config_start = str(full_forcing_start.date())  # e.g., '2012-01-01'
        config_end = str(full_forcing_start.date())

        sim.update_config({
            "model": {
                "control": {
                    "start_time": config_start,
                    "end_time": config_end,
                }
            }
        })

        # Verify config was updated
        assert sim._config.model.control.start_time == config_start
        assert sim._config.model.control.end_time == config_end

        # Run WITHOUT passing start_date/end_date arguments
        # Should use config values as fallback
        output = sim.run()

        # Verify results are filtered to the config date range
        assert output is not None
        assert len(output.df) > 0

        # A date-only bound covers the whole day under interval-end stamping:
        # exactly one day of rows, from the first row after midnight up to and
        # including the row stamped at the following midnight.
        assert len(output.times) == expected_timesteps_per_day, (
            f"Expected {expected_timesteps_per_day} timesteps for 1 day "
            f"(at {timestep_minutes}-min resolution), got {len(output.times)}. "
            f"Config date range not being respected (full forcing has {full_forcing_len})."
        )
        assert output.times.min() == full_forcing_start
        assert output.times.max() == pd.Timestamp(config_end) + pd.Timedelta(days=1)


class TestResultsDeprecated:
    """``sim.results`` is deprecated; its warning and hand-out (gh#2557)."""

    @staticmethod
    def _run_short(short_sample_sim):
        sim = short_sample_sim()
        output = sim.run(end_date=sim.forcing.index[23])
        return sim, output

    def test_results_warning_names_no_past_removal_version(self, short_sample_sim):
        sim, _ = self._run_short(short_sample_sim)

        with pytest.warns(DeprecationWarning) as record:
            _ = sim.results

        messages = [str(w.message) for w in record]
        assert any(
            "sim.results is deprecated and will be removed in a future release"
            in message
            for message in messages
        ), messages
        assert not any("2026.1" in message for message in messages), messages

    @pytest.mark.filterwarnings("ignore:sim.results is deprecated:DeprecationWarning")
    def test_results_equals_output_df_but_is_a_separate_frame(self, short_sample_sim):
        """As documented in ``docs/source/api/io-data-structures.rst``."""
        sim, output = self._run_short(short_sample_sim)

        results = sim.results

        assert results.equals(output.df)
        assert results is not output.df
        assert results is not sim.results

    @pytest.mark.filterwarnings("ignore:sim.results is deprecated:DeprecationWarning")
    def test_writes_to_results_do_not_change_stored_output(self, short_sample_sim):
        """Same contract as ``output.df`` (gh#1849): no write reaches the output."""
        sim, output = self._run_short(short_sample_sim)
        before = output.df.copy()

        results = sim.results
        if _copy_on_write_active():
            # The write copies the touched data: it lands in ``results`` only.
            results.iloc[0, 0] = -999.0
            assert results.iloc[0, 0] == pytest.approx(-999.0)
        else:
            # pandas 2 without copy-on-write: the frame is a read-only view.
            with pytest.raises(ValueError, match="read-only"):
                results.iloc[0, 0] = -999.0

        pd.testing.assert_frame_equal(sim.output.df, before)


class TestSave:
    """Test result saving."""

    def test_save_default(self, completed_sample_sim, tmp_path):
        """Test saving results.

        ``save()`` only reads ``completed_sample_sim`` and writes to
        ``tmp_path``; it does not mutate the simulation, so the session-
        shared completed sim is safe to reuse here.
        """
        paths = completed_sample_sim.save(tmp_path)
        assert isinstance(paths, list)
        assert len(paths) > 0
        assert any(Path(p).exists() for p in paths)
        assert any("checkpoint.json" in Path(p).name for p in paths)
        assert not any("df_state" in Path(p).name for p in paths)

    def test_save_without_results(self):
        """Test save fails without results."""
        sim = SUEWSSimulation()
        with pytest.raises(RuntimeError, match="No simulation results"):
            sim.save()


class TestReset:
    """Test reset functionality."""

    def test_reset_clears_results(self):
        """Test reset clears results."""
        # Run simulation
        df_state, df_forcing = load_sample_frames()
        sim = SUEWSSimulation()
        sim._df_state_init = df_state
        sim.update_forcing(df_forcing.iloc[:24])
        sim.run()

        # Reset
        sim.reset()
        assert sim._df_output is None
        assert sim._run_completed is False

        # Can run again
        results = sim.run()
        assert results is not None


class TestIntegration:
    """Test complete workflows."""

    def test_yaml_workflow(self, tmp_path):
        """Test YAML config → run → save workflow."""
        yaml_path = files("supy").joinpath("sample_data/sample_config.yml")

        # Load from YAML
        sim = SUEWSSimulation(str(yaml_path))

        # Override with short forcing
        _, df_forcing = load_sample_frames()
        sim.update_forcing(df_forcing.iloc[:48])  # 4 hours

        # Run and save (bound the run to the short forcing loaded above)
        results = sim.run(end_date=sim.forcing.index[-1])
        paths = sim.save(tmp_path)

        assert len(results) > 0
        assert len(paths) > 0


class TestEnhancements:
    """Test new enhancements to SUEWSSimulation class."""

    def test_repr_not_configured(self):
        """Test repr for unconfigured simulation."""
        sim = SUEWSSimulation()
        repr_str = repr(sim)
        assert "Not configured" in repr_str
        assert "SUEWSSimulation" in repr_str

    def test_repr_ready(self, short_sample_sim):
        """Test repr for configured simulation."""
        sim = short_sample_sim()
        repr_str = repr(sim)
        assert "Ready" in repr_str
        assert "site" in repr_str
        assert "timesteps" in repr_str

    def test_repr_complete(self, completed_sample_sim):
        """Test repr after running."""
        repr_str = repr(completed_sample_sim)
        assert "Complete" in repr_str
        assert "results" in repr_str

    def test_state_properties(self, short_sample_sim):
        """Test state property access."""
        sim = short_sample_sim()
        assert sim.state_init is not None
        assert sim.state_final is None

        sim.run(end_date=sim.forcing.index[23])
        assert sim.state_final is not None

    def test_validation_methods(self, short_sample_sim):
        """Test is_ready and is_complete."""
        sim = SUEWSSimulation()
        assert not sim.is_ready()
        assert not sim.is_complete()

        sim = short_sample_sim()
        assert sim.is_ready()
        assert not sim.is_complete()

        sim.run(end_date=sim.forcing.index[23])
        assert sim.is_complete()


class TestMethodChaining:
    """Test method chaining support."""

    def test_fluent_interface(self):
        """Test complete fluent workflow."""
        yaml_path = files("supy").joinpath("sample_data/sample_config.yml")
        _, df_forcing = load_sample_frames()

        sim = (
            SUEWSSimulation()
            .update_config(str(yaml_path))
            .update_forcing(df_forcing.iloc[:24])
        )

        assert sim.is_ready()

        # Now run (bound to the short forcing loaded above)
        sim.run(end_date=sim.forcing.index[-1])
        assert sim.is_complete()

        assert sim.reset() is sim
        sim.run(end_date=sim.forcing.index[-1])
        assert sim.is_complete()


class TestGetVariable:
    """Test variable extraction helper method."""

    def test_get_variable_with_group(self, completed_sample_sim):
        """Explicit group= keeps the two-level (group, var) columns.

        Before single-group variables were recognised, every variable took
        the (group, var) cross-section; existing ``group=`` calls, including
        the documented ``get_variable('QH', group='SUEWS')``, must keep it.
        """
        df_output = completed_sample_sim.output.df
        qh = completed_sample_sim.get_variable("QH", group="SUEWS")
        assert qh.columns.names == ["group", "var"]
        assert qh.columns.tolist() == [("SUEWS", "QH")]
        assert len(qh) == len(completed_sample_sim.forcing)
        pd.testing.assert_frame_equal(
            qh, df_output.xs(("SUEWS", "QH"), level=("group", "var"), axis=1)
        )
        # The output accessors return the same structure for the same call.
        pd.testing.assert_frame_equal(
            completed_sample_sim.output.get_variable("QH", group="SUEWS"), qh
        )

    @pytest.mark.parametrize("accessor", ["simulation", "output"])
    def test_get_variable_ambiguous_raises(self, completed_sample_sim, accessor):
        """Test get_variable raises error for ambiguous variable without group."""
        # QS is defined in SUEWS and ESTM; QH exists only in SUEWS.
        output = completed_sample_sim.output
        assert ("SUEWS", "QS") in output.df.columns
        assert ("ESTM", "QS") in output.df.columns
        target = completed_sample_sim if accessor == "simulation" else output
        with pytest.raises(ValueError, match="appears in multiple groups"):
            target.get_variable("QS")

    @pytest.mark.parametrize("accessor", ["simulation", "output"])
    def test_get_variable_former_name_names_replacement(
        self, completed_sample_sim, accessor
    ):
        """A name retired by an output contract is answered with its replacement (gh#2816)."""
        output = completed_sample_sim.output
        assert "P_day" not in output.df.columns.get_level_values("var")
        target = completed_sample_sim if accessor == "simulation" else output
        with pytest.raises(ValueError, match="renamed to 'Rain_daily'"):
            target.get_variable("P_day")
        with pytest.raises(ValueError, match="renamed to 'Rain_daily'"):
            target.get_variable("P_day", group="DailyState")

    def test_get_variable_single_group(self, completed_sample_sim):
        """Resolve QH without a group while retaining simulation result columns."""
        df_output = completed_sample_sim.output.df
        expected = df_output.xs("QH", level="var", axis=1)
        assert expected.columns.tolist() == ["SUEWS"]
        pd.testing.assert_frame_equal(
            completed_sample_sim.get_variable("QH"), expected
        )

    def test_output_get_variable_single_group(self, completed_sample_sim):
        """Resolve QH through the output method and attribute access."""
        output = completed_sample_sim.output
        expected = output.df.xs(("SUEWS", "QH"), level=("group", "var"), axis=1)
        assert expected.shape[1] == 1
        pd.testing.assert_frame_equal(output.get_variable("QH"), expected)
        pd.testing.assert_frame_equal(output.QH, expected)
        pd.testing.assert_frame_equal(output.get_variable("qh"), expected)
        pd.testing.assert_frame_equal(
            output.get_variable("qh", group="suews"), expected
        )

    @pytest.mark.parametrize("key", ["QH", "qh"])
    def test_output_subscription_single_group(self, completed_sample_sim, key):
        """``output["QH"]`` selects the variable, case-insensitively."""
        output = completed_sample_sim.output
        expected = output.df.xs(("SUEWS", "QH"), level=("group", "var"), axis=1)
        pd.testing.assert_frame_equal(output[key], expected)

    def test_get_variable_not_run(self, short_sample_sim):
        """Test get_variable fails gracefully if not run."""
        # Must be a fresh, un-run sim (asserts pre-run behaviour), so this
        # cannot share `completed_sample_sim`.
        sim = short_sample_sim()
        with pytest.raises(RuntimeError, match="No results available"):
            sim.get_variable("QH")

    def test_get_variable_invalid_name(self, completed_sample_sim):
        """Test get_variable with invalid variable name."""
        with pytest.raises(ValueError, match="not found"):
            completed_sample_sim.get_variable("INVALID_VAR")

    def test_get_variable_wrong_group(self, completed_sample_sim):
        """Test get_variable with wrong group specification."""
        # QH exists but not in a non-existent group
        with pytest.raises(
            ValueError,
            match="only exists in group 'SUEWS', not in 'NONEXISTENT_GROUP'",
        ):
            completed_sample_sim.get_variable("QH", group="NONEXISTENT_GROUP")


@pytest.fixture(scope="module")
def two_grid_sim(sample_config_loaded, sample_forcing_parsed):
    """Completed two-grid simulation with distinct site names and surface fractions."""
    cfg = sample_config_loaded.model_copy(deep=True)
    site_north = cfg.sites[0].model_copy(deep=True)
    site_north.name = "North"
    site_north.gridiv = 1

    site_south = cfg.sites[0].model_copy(deep=True)
    site_south.name = "South"
    site_south.gridiv = 2
    # Shift land-cover fractions so grid 1 and grid 2 produce distinct fluxes.
    lc = site_south.properties.land_cover
    lc.paved.sfr = 0.05
    lc.bldgs.sfr = 0.05
    lc.evetr.sfr = 0.05
    lc.dectr.sfr = 0.05
    lc.grass.sfr = 0.70
    lc.bsoil.sfr = 0.05
    lc.water.sfr = 0.05

    cfg.sites = [site_north, site_south]
    _, df_forcing = sample_forcing_parsed(12)

    sim = SUEWSSimulation()
    sim.update_config(cfg, auto_load_forcing=False)
    sim.update_forcing(df_forcing)
    sim.run(
        start_date=df_forcing.index[0],
        end_date=df_forcing.index[-1],
        n_jobs=1,
    )
    return sim


class TestGetVariableMultiGrid:
    """Two-grid contract tests for ``get_variable(..., site=/grid=)`` (#2212)."""

    @pytest.mark.parametrize("grid_id", [1, 2, np.int64(2)])
    def test_integer_grid_id_selects_rows_not_columns(self, two_grid_sim, grid_id):
        """Integer ``site=`` / ``grid=`` selects rows for ``gridiv``, not column positions."""
        output = two_grid_sim.output
        expected_grouped = output.df.xs(
            ("SUEWS", "QH"), level=("group", "var"), axis=1
        ).xs(int(grid_id), level="grid")
        expected_ungrouped = output.df.xs("QH", level="var", axis=1).xs(
            int(grid_id), level="grid"
        )

        sim_grouped = two_grid_sim.get_variable("QH", group="SUEWS", site=grid_id)
        out_grouped = output.get_variable("QH", group="SUEWS", grid=grid_id)
        out_ungrouped = output.get_variable("QH", grid=grid_id)
        sim_ungrouped = two_grid_sim.get_variable("QH", site=grid_id)

        assert isinstance(sim_grouped, pd.DataFrame)
        assert sim_grouped.shape == (12, 1)
        assert isinstance(sim_grouped.index, pd.DatetimeIndex)
        assert sim_grouped.columns.tolist() == [("SUEWS", "QH")]
        pd.testing.assert_frame_equal(sim_grouped, expected_grouped)
        pd.testing.assert_frame_equal(out_grouped, expected_grouped)
        pd.testing.assert_frame_equal(out_ungrouped, expected_grouped)
        assert sim_ungrouped.columns.tolist() == ["SUEWS"]
        pd.testing.assert_frame_equal(sim_ungrouped, expected_ungrouped)

    def test_two_grids_produce_distinct_selected_series(self, two_grid_sim):
        """Grid 1 and grid 2 selections return their own distinct values."""
        g1 = two_grid_sim.get_variable("QH", group="SUEWS", site=1)
        g2 = two_grid_sim.get_variable("QH", group="SUEWS", site=2)
        all_rows = two_grid_sim.get_variable("QH", group="SUEWS")

        assert len(all_rows) == len(g1) + len(g2) == 24
        assert not g1.equals(g2)

    @pytest.mark.parametrize("site_name,expected_grid", [("North", 1), ("South", 2)])
    def test_string_site_name_resolves_to_grid_id(
        self, two_grid_sim, site_name, expected_grid
    ):
        """String site names resolve to the configured ``gridiv`` on both accessors."""
        output = two_grid_sim.output
        expected = two_grid_sim.get_variable("QH", group="SUEWS", site=expected_grid)

        pd.testing.assert_frame_equal(
            two_grid_sim.get_variable("QH", group="SUEWS", site=site_name),
            expected,
        )
        pd.testing.assert_frame_equal(
            output.get_variable("QH", group="SUEWS", grid=site_name),
            expected,
        )

    @pytest.mark.parametrize("grid_text,expected_grid", [("1", 1), ("2", 2)])
    def test_string_integer_grid_id_resolves(
        self, two_grid_sim, grid_text, expected_grid
    ):
        """Numeric grid ID strings select the matching integer grid ID."""
        output = two_grid_sim.output
        expected = output.get_variable("QH", group="SUEWS", grid=expected_grid)

        pd.testing.assert_frame_equal(
            two_grid_sim.get_variable("QH", group="SUEWS", site=grid_text),
            expected,
        )
        pd.testing.assert_frame_equal(
            output.get_variable("QH", group="SUEWS", grid=grid_text),
            expected,
        )

        # Bare SUEWSOutput without config still resolves integer and numeric-string grid IDs.
        bare_output = suews_sim_module.SUEWSOutput(output.df, output.state_final)
        pd.testing.assert_frame_equal(
            bare_output.get_variable("QH", group="SUEWS", grid=expected_grid),
            expected,
        )
        pd.testing.assert_frame_equal(
            bare_output.get_variable("QH", group="SUEWS", grid=grid_text),
            expected,
        )

    @pytest.mark.parametrize("bad_selector", [0, 99, "0", "99", "Unknown", "1_0"])
    def test_unknown_grid_or_site_raises_value_error(self, two_grid_sim, bad_selector):
        """Absent grid IDs (including old positional 0) and unknown names raise ValueError."""
        with pytest.raises(ValueError, match=r"Available grid IDs: \[1, 2\]"):
            two_grid_sim.get_variable("QH", group="SUEWS", site=bad_selector)
        with pytest.raises(ValueError, match=r"Available grid IDs: \[1, 2\]"):
            two_grid_sim.output.get_variable("QH", group="SUEWS", grid=bad_selector)

    @pytest.mark.parametrize("bad_type", [True, False, 1.5, [1]])
    def test_invalid_selector_type_raises_type_error(self, two_grid_sim, bad_type):
        """Booleans and non-(int, str) selectors raise TypeError instead of indexing columns."""
        with pytest.raises(TypeError, match="integer grid ID or string"):
            two_grid_sim.get_variable("QH", group="SUEWS", site=bad_type)
        with pytest.raises(TypeError, match="integer grid ID or string"):
            two_grid_sim.output.get_variable("QH", group="SUEWS", grid=bad_type)

    def test_ambiguous_duplicate_site_name_raises(self, two_grid_sim):
        """Duplicate site names across grids raise ValueError instead of picking the first."""
        dup_cfg = two_grid_sim.config.model_copy(deep=True)
        dup_cfg.sites[0].name = "SharedSite"
        dup_cfg.sites[1].name = "SharedSite"
        dup_output = suews_sim_module.SUEWSOutput(
            two_grid_sim.output.df,
            two_grid_sim.output.state_final,
            config=dup_cfg,
        )
        with pytest.raises(ValueError, match=r"ambiguous.*\[1, 2\]"):
            dup_output.get_variable("QH", group="SUEWS", grid="SharedSite")

    @pytest.mark.parametrize("group", ["SUEWS", "ESTM"])
    def test_multi_group_variable_with_grid_filter(self, two_grid_sim, group):
        """Multi-group variables disambiguate by ``group=`` and filter rows by ``site=/grid=``."""
        output = two_grid_sim.output
        expected = output.df.xs((group, "QS"), level=("group", "var"), axis=1).xs(
            2, level="grid"
        )
        pd.testing.assert_frame_equal(
            two_grid_sim.get_variable("QS", group=group, site=2), expected
        )
        pd.testing.assert_frame_equal(
            output.get_variable("QS", group=group, grid=2), expected
        )
        with pytest.raises(ValueError, match="appears in multiple groups"):
            two_grid_sim.get_variable("QS", site=2)
        with pytest.raises(ValueError, match="appears in multiple groups"):
            output.get_variable("QS", grid=2)

    def test_single_level_index_without_grid_level_raises(self, two_grid_sim):
        """Filtering a frame that has no ``grid`` index level raises a clear ValueError."""
        single_index_df = two_grid_sim.output.df.xs(1, level="grid")
        out = suews_sim_module.SUEWSOutput(
            single_index_df, two_grid_sim.output.state_final
        )
        with pytest.raises(ValueError, match="no 'grid' level"):
            out.get_variable("QH", group="SUEWS", grid=1)

    def test_site_name_mapping_survives_config_replacement_and_mutation(
        self, sample_config_loaded, sample_forcing_parsed
    ):
        """Post-run config mutation or ``update_config`` cannot remap existing output site names."""
        cfg = sample_config_loaded.model_copy(deep=True)
        site_north = cfg.sites[0].model_copy(deep=True)
        site_north.name = "North"
        site_north.gridiv = 1

        site_south = cfg.sites[0].model_copy(deep=True)
        site_south.name = "South"
        site_south.gridiv = 2
        lc = site_south.properties.land_cover
        lc.paved.sfr = 0.05
        lc.bldgs.sfr = 0.05
        lc.evetr.sfr = 0.05
        lc.dectr.sfr = 0.05
        lc.grass.sfr = 0.70
        lc.bsoil.sfr = 0.05
        lc.water.sfr = 0.05
        cfg.sites = [site_north, site_south]

        _, df_forcing = sample_forcing_parsed(12)
        sim = SUEWSSimulation()
        sim.update_config(cfg, auto_load_forcing=False)
        sim.update_forcing(df_forcing)
        output = sim.run(
            start_date=df_forcing.index[0],
            end_date=df_forcing.index[-1],
            n_jobs=1,
        )

        expected_north = output.get_variable("QH", group="SUEWS", grid=1)
        expected_south = output.get_variable("QH", group="SUEWS", grid=2)
        assert not expected_north.equals(expected_south)

        # 1. In-place mutation of the config object referenced by sim and output
        sim.config.sites[0].gridiv = 2
        sim.config.sites[1].gridiv = 1
        pd.testing.assert_frame_equal(
            output.get_variable("QH", group="SUEWS", grid="North"), expected_north
        )
        pd.testing.assert_frame_equal(
            output.to_units({"QH": "W m-2"}).get_variable(
                "QH", group="SUEWS", grid="North"
            ),
            expected_north,
        )
        pd.testing.assert_frame_equal(
            output.resample("h").get_variable("QH", group="SUEWS", grid="North"),
            output.resample("h").get_variable("QH", group="SUEWS", grid=1),
        )
        pd.testing.assert_frame_equal(
            sim.get_variable("QH", group="SUEWS", site="North"), expected_north
        )
        pd.testing.assert_frame_equal(
            sim.output.get_variable("QH", group="SUEWS", grid="North"), expected_north
        )

        # 2. Replacing config via update_config without rerunning keeps the run's mapping
        swapped_cfg = cfg.model_copy(deep=True)
        swapped_cfg.sites[0].name = "South"
        swapped_cfg.sites[1].name = "North"
        sim.update_config(swapped_cfg, auto_load_forcing=False)
        pd.testing.assert_frame_equal(
            sim.get_variable("QH", group="SUEWS", site="North"), expected_north
        )
        pd.testing.assert_frame_equal(
            sim.output.get_variable("QH", group="SUEWS", grid="North"), expected_north
        )
        pd.testing.assert_frame_equal(
            output.get_variable("QH", group="SUEWS", grid="North"), expected_north
        )


class TestPathResolution:
    """Test forcing file path resolution."""

    def test_resolve_absolute_path_unchanged(self, tmp_path):
        """Test that absolute paths are returned unchanged."""
        # Create config file
        config_file = tmp_path / "config.yml"
        config_file.write_text("sites:\n  - name: test\n", encoding="utf-8")

        sim = SUEWSSimulation()
        sim._config_path = config_file

        # Absolute path should be returned as-is
        abs_path = str((tmp_path / "forcing.txt").resolve())
        result = sim._resolve_single_path(abs_path)
        assert result == abs_path

    def test_resolve_relative_path_to_config(self, tmp_path):
        """Test that relative paths are resolved relative to config file."""
        # Create config file and forcing file
        config_file = tmp_path / "config.yml"
        config_file.write_text("sites:\n  - name: test\n", encoding="utf-8")
        forcing_file = tmp_path / "forcing.txt"
        forcing_file.write_text("# forcing data", encoding="utf-8")

        sim = SUEWSSimulation()
        sim._config_path = config_file

        # Relative path should be resolved relative to config directory
        result = sim._resolve_single_path("forcing.txt")
        assert result == str(tmp_path / "forcing.txt")

    def test_resolve_relative_path_list(self, tmp_path):
        """Test that list of relative paths are all resolved."""
        config_file = tmp_path / "config.yml"
        config_file.write_text("sites:\n  - name: test\n", encoding="utf-8")

        sim = SUEWSSimulation()
        sim._config_path = config_file

        paths = ["forcing1.txt", "forcing2.txt"]
        result = sim._resolve_forcing_paths(paths)

        assert isinstance(result, list)
        assert len(result) == 2
        assert result[0] == str(tmp_path / "forcing1.txt")
        assert result[1] == str(tmp_path / "forcing2.txt")

    def test_resolve_mixed_absolute_relative_list(self, tmp_path):
        """Test list with mixed absolute and relative paths."""
        config_file = tmp_path / "config.yml"
        config_file.write_text("sites:\n  - name: test\n", encoding="utf-8")

        sim = SUEWSSimulation()
        sim._config_path = config_file

        paths = [str((tmp_path / "forcing.txt").resolve()), "relative_forcing.txt"]
        result = sim._resolve_forcing_paths(paths)

        assert result[0] == paths[0]  # unchanged
        assert result[1] == str(tmp_path / "relative_forcing.txt")  # resolved

    def test_resolve_path_with_parent_references(self, tmp_path):
        """Test that paths with '..' work correctly (intentionally allowed)."""
        # Create nested directory structure
        config_dir = tmp_path / "configs"
        config_dir.mkdir()
        forcing_dir = tmp_path / "forcing"
        forcing_dir.mkdir()

        config_file = config_dir / "config.yml"
        config_file.write_text("sites:\n  - name: test\n", encoding="utf-8")

        sim = SUEWSSimulation()
        sim._config_path = config_file

        # Path using '..' to go up and into sibling directory
        result = sim._resolve_single_path("../forcing/data.txt")

        # Should resolve correctly (not blocked by security check)
        expected = (forcing_dir / "data.txt").resolve()
        assert Path(result).resolve() == expected


class TestContinuationRuns:
    """Test continuation runs using typed checkpoints."""

    def test_from_checkpoint_file(self, short_sample_sim, tmp_path):
        """Test loading typed checkpoint JSON for continuation."""
        # Run initial simulation
        sim1 = short_sample_sim()

        # Save full forcing before subsetting
        df_forcing_full = sim1.forcing.df.copy()

        df_forcing = df_forcing_full.iloc[:TIMESTEPS_PER_DAY]  # First day only
        sim1.update_forcing(df_forcing)
        output1 = sim1.run(end_date=df_forcing.index[-1])
        assert isinstance(output1.checkpoint, SUEWSCheckpoint)

        # Save checkpoint
        paths = sim1.save(str(tmp_path))

        checkpoint_file = [p for p in paths if "checkpoint.json" in str(p)][0]
        assert Path(checkpoint_file).exists()

        # Load state for continuation
        sim2 = SUEWSSimulation.from_checkpoint(sim1.config, checkpoint_file)
        assert sim2.checkpoint is not None
        assert sim2.is_ready() is False  # No forcing yet

        # Add forcing and run continuation
        df_forcing_2 = df_forcing_full.iloc[
            TIMESTEPS_PER_DAY : TIMESTEPS_PER_DAY * 2
        ]  # Second day
        sim2.update_forcing(df_forcing_2)
        assert sim2.is_ready() is True

        sim2.run(start_date=df_forcing_2.index[0], end_date=df_forcing_2.index[-1])
        assert sim2.is_complete() is True

    def test_save_parquet_writes_checkpoint_not_df_state(
        self, short_sample_sim, tmp_path
    ):
        """Test OOP parquet save writes checkpoint as the restart artifact."""
        pytest.importorskip("pyarrow", reason="Parquet support requires pyarrow")

        # Run initial simulation
        sim1 = short_sample_sim()

        # Save full forcing before subsetting
        df_forcing_full = sim1.forcing.df.copy()

        df_forcing = df_forcing_full.iloc[:TIMESTEPS_PER_DAY]  # First day only
        sim1.update_forcing(df_forcing)
        sim1.run(end_date=df_forcing.index[-1])

        # Save output in Parquet format
        paths = sim1.save(str(tmp_path), format="parquet")

        checkpoint_file = [p for p in paths if "checkpoint.json" in str(p)][0]
        assert Path(checkpoint_file).exists()
        assert not any("SUEWS_state_final.parquet" in str(p) for p in paths)

        # Load state for continuation
        sim2 = SUEWSSimulation.from_checkpoint(sim1.config, checkpoint_file)
        assert sim2.checkpoint is not None

        # Continue simulation
        df_forcing_2 = df_forcing_full.iloc[
            TIMESTEPS_PER_DAY : TIMESTEPS_PER_DAY * 2
        ]  # Second day
        sim2.update_forcing(df_forcing_2)
        sim2.run(start_date=df_forcing_2.index[0], end_date=df_forcing_2.index[-1])
        assert sim2.is_complete() is True

    def test_from_state_dataframe(self, short_sample_sim):
        """Test loading state from DataFrame directly."""
        # Run initial simulation
        sim1 = short_sample_sim()

        # Save full forcing before subsetting
        df_forcing_full = sim1.forcing.df.copy()

        df_forcing = df_forcing_full.iloc[:TIMESTEPS_PER_DAY]
        sim1.update_forcing(df_forcing)
        sim1.run(end_date=df_forcing.index[-1])

        # Get state DataFrame directly
        df_state_final = sim1.state_final

        # Create new simulation from DataFrame
        with pytest.warns(DeprecationWarning, match="legacy DFState"):
            sim2 = SUEWSSimulation.from_state(df_state_final)
        assert sim2._df_state_init is not None
        assert sim2.is_ready() is False  # No forcing yet

        # Continue simulation
        df_forcing_2 = df_forcing_full.iloc[TIMESTEPS_PER_DAY : TIMESTEPS_PER_DAY * 2]
        sim2.update_forcing(df_forcing_2)
        sim2.run(start_date=df_forcing_2.index[0], end_date=df_forcing_2.index[-1])
        assert sim2.is_complete() is True

    def test_from_state_version_warning(self, sample_forcing_parsed, tmp_path):
        """Test version compatibility warning."""

        # Create a state file with different version. Only the state frame is
        # read here, so take it from the shared parse rather than building a
        # simulation.
        df_state, _ = sample_forcing_parsed(0)

        # Modify version to trigger warning
        df_state[("version", "0")] = "9999.99.99"

        # Save modified state
        state_file = tmp_path / "df_state_old.csv"
        df_state.to_csv(state_file)

        # Loading should trigger legacy and version warnings
        with pytest.warns(Warning) as warning_record:
            sim2 = SUEWSSimulation.from_state(state_file)

        warning_messages = [str(item.message) for item in warning_record]
        assert any("legacy DFState" in msg for msg in warning_messages)
        assert any("compatibility issues" in msg for msg in warning_messages)
        assert sim2._df_state_init is not None

    def test_from_state_file_not_found(self):
        """Test error handling for missing state file."""
        with pytest.raises(FileNotFoundError):
            SUEWSSimulation.from_state("nonexistent_state.csv")

    def test_from_state_unsupported_format(self, tmp_path):
        """Test error handling for unsupported file format."""
        invalid_file = tmp_path / "state.txt"
        invalid_file.write_text("dummy content", encoding="utf-8")

        with pytest.raises(ValueError, match="Unsupported state file format"):
            SUEWSSimulation.from_state(invalid_file)
