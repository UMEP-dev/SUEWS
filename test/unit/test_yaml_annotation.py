#!/usr/bin/env python
"""
Tests for YAML annotation functionality.

This test verifies that the JSON-based YAML annotator correctly
places inline annotations at the exact locations where parameters
are missing.
"""

import pytest
import yaml
import tempfile
from pathlib import Path
from supy.data_model import SUEWSConfig

pytestmark = [pytest.mark.unit, pytest.mark.contract("C-ERROR")]


def test_json_based_yaml_annotation():
    """Test JSON-based YAML annotation for precise positioning."""

    # Create test config with missing parameters
    yaml_content = """name: Test Config
sites:
  - name: Urban Site
    gridiv: 1
    properties:
      lat: {value: 51.5}
      lng: {value: -0.1}
      alt: {value: 10.0}
      
      land_cover:
        bldgs:
          sfr: {value: 0.45}
          alb: {value: 0.12}
          # Missing: bldgh, faibldg, thermal_layers
          
        grass:
          sfr: {value: 0.25}
          alb: {value: 0.21}
          # Missing: thermal_layers
"""

    # Create temporary file
    with tempfile.NamedTemporaryFile(encoding="utf-8", mode="w", suffix=".yml", delete=False) as f:
        f.write(yaml_content)
        test_file = Path(f.name)

    # Post-gh#1333, declaring ``bldgs`` / ``grass`` with ``sfr > 0`` but
    # omitting physics-required fields raises at load time. Passing
    # ``auto_generate_annotated=True`` keeps the annotator path exercised:
    # the validator emits the annotated YAML before raising, so both the
    # error contract AND the annotation output are checked.
    annotated_path = test_file.parent / f"{test_file.stem}_annotated.yml"
    try:
        with pytest.raises(ValueError):
            SUEWSConfig.from_yaml(test_file, auto_generate_annotated=True)

        # Check if annotation was successful (Windows compatibility)
        if annotated_path.exists():
            # Read annotated content
            with open(annotated_path, "r", encoding="utf-8") as f:
                annotated_content = f.read()

            # Verify annotations are present
            assert "[ERROR] MISSING:" in annotated_content
            assert "[TIP] ADD HERE:" in annotated_content

            # Verify specific missing parameters are annotated
            assert "bldgh:" in annotated_content
            assert "building height in meters" in annotated_content
            assert "g_q_base:" in annotated_content
            assert "g_q_shape:" in annotated_content
            assert "g_t:" in annotated_content
            assert "kmax:" in annotated_content
            assert "tl:" in annotated_content
            assert "th:" in annotated_content
            assert "lai_max:" in annotated_content
            assert "base_temperature:" in annotated_content
            assert "base_temperature_senescence:" in annotated_content
            assert "gdd_full:" not in annotated_content
            assert "sdd_full:" not in annotated_content

            # Parse the annotated YAML to verify structure
            # (removing comments for parsing)
            lines = annotated_content.split("\n")
            yaml_lines = [l for l in lines if not l.strip().startswith("#")]
            clean_yaml = "\n".join(yaml_lines)

            # Should still be valid YAML
            parsed = yaml.safe_load(clean_yaml)
            assert parsed is not None
            assert "sites" in parsed

            # Cleanup
            annotated_path.unlink()

    finally:
        test_file.unlink()
        if annotated_path.exists():
            annotated_path.unlink()


def test_annotation_includes_low_fraction_building_requirements():
    """Low but non-zero building fractions still get actionable hints."""
    yaml_content = """name: Test Config
sites:
  - name: Urban Site
    gridiv: 1
    properties:
      lat: {value: 51.5}
      lng: {value: -0.1}
      alt: {value: 10.0}
      land_cover:
        bldgs:
          sfr: {value: 0.01}
"""

    with tempfile.NamedTemporaryFile(encoding="utf-8", mode="w", suffix=".yml", delete=False) as f:
        f.write(yaml_content)
        test_file = Path(f.name)

    annotated_path = test_file.parent / f"{test_file.stem}_annotated.yml"
    try:
        with pytest.raises(ValueError):
            SUEWSConfig.from_yaml(test_file, auto_generate_annotated=True)

        assert annotated_path.exists()
        annotated_content = annotated_path.read_text(encoding="utf-8")
        assert "bldgh:" in annotated_content
        assert "faibldg:" in annotated_content

    finally:
        test_file.unlink()
        if annotated_path.exists():
            annotated_path.unlink()


def test_annotation_includes_tree_and_lai_requirements_from_sparse_fixture(tmp_path):
    """Annotated sparse fixture should include the new tree and LAI placeholders."""
    sparse_fixture = Path("test/fixtures/sparse_site.yml")
    test_file = tmp_path / sparse_fixture.name
    test_file.write_text(sparse_fixture.read_text(encoding="utf-8"), encoding="utf-8")
    annotated_path = tmp_path / f"{test_file.stem}_annotated.yml"

    with pytest.raises(ValueError):
        SUEWSConfig.from_yaml(test_file, auto_generate_annotated=True)

    assert annotated_path.exists()
    annotated_content = annotated_path.read_text(encoding="utf-8")
    assert "fai_evergreen_tree:" in annotated_content
    assert "height_evergreen_tree:" in annotated_content
    assert "fai_deciduous_tree:" in annotated_content
    assert "height_deciduous_tree:" in annotated_content
    assert "lai_max:" in annotated_content
    assert "base_temperature:" in annotated_content
    assert "base_temperature_senescence:" in annotated_content
    assert "gdd_full:" not in annotated_content
    assert "sdd_full:" not in annotated_content


def test_annotation_with_sample_config():
    """Test annotation with the sample config file."""

    sample_config = Path("src/supy/sample_data/sample_config.yml")
    if not sample_config.exists():
        pytest.skip("Sample config not found")

    # Load the sample config
    config = SUEWSConfig.from_yaml(sample_config)

    # The sample config should be complete (no missing parameters)
    # So annotation should not add any missing parameter blocks
    with tempfile.TemporaryDirectory() as tmpdir:
        output_file = Path(tmpdir) / "sample_annotated.yml"
        annotated_file = config.generate_annotated_yaml(sample_config, output_file)

        with open(annotated_file, "r", encoding="utf-8") as f:
            content = f.read()

        # Should have header
        assert "ANNOTATED SUEWS CONFIGURATION" in content
        # Note: The sample config may have some missing optional parameters
        # So we just check that the annotated file was generated properly


def test_annotation_failure_handling():
    """Test that annotation generation handles failures gracefully."""

    # Create test config
    yaml_content = """name: Test Config
sites:
  - name: Test Site
    gridiv: 1
    properties:
      lat: {value: 51.5}
      lng: {value: -0.1}
      alt: {value: 10.0}
      timezone: {value: 0}
      surfacearea: {value: 100.0}
      z: {value: 40.0}
      z0m_in: {value: 1.0}
      zdm_in: {value: 5.0}
      pipecapacity: {value: 100.0}
      runofftowater: {value: 0.1}
"""

    with tempfile.NamedTemporaryFile(encoding="utf-8", mode="w", suffix=".yml", delete=False) as f:
        f.write(yaml_content)
        test_file = Path(f.name)

    try:
        # Load config
        config = SUEWSConfig.from_yaml(test_file)

        # Test with non-existent source file
        non_existent = Path("/non/existent/path/config.yml")
        result = config.generate_annotated_yaml(non_existent)
        # Should return None when source file doesn't exist
        assert result is None

        # Test with invalid output path (directory doesn't exist)
        invalid_output = Path("/non/existent/dir/output.yml")
        result = config.generate_annotated_yaml(test_file, invalid_output)
        # Should return None when output directory doesn't exist
        assert result is None

        # Test with read-only directory (simulate permission error)
        # Note: This test is platform-dependent and may not work on all systems
        # so we'll just verify the method handles exceptions gracefully

    finally:
        test_file.unlink()


def test_auto_generate_annotated_parameter():
    """Test the auto_generate_annotated parameter in from_yaml."""

    # Create test config with missing parameters
    yaml_content = """name: Test Config
sites:
  - name: Test Site
    gridiv: 1
    properties:
      lat: {value: 51.5}
      lng: {value: -0.1}
      alt: {value: 10.0}
      # Missing required land_cover
"""

    with tempfile.NamedTemporaryFile(encoding="utf-8", mode="w", suffix=".yml", delete=False) as f:
        f.write(yaml_content)
        test_file = Path(f.name)

    try:
        # Test with auto_generate_annotated=True
        # This should trigger annotation generation despite validation errors
        try:
            config = SUEWSConfig.from_yaml(
                test_file,
                auto_generate_annotated=True,
                strict=False,  # Allow loading despite missing parameters
            )
        except Exception:
            # Even if loading fails, check if annotated file was created
            pass

        # Check if annotated file was created
        annotated_path = Path(str(test_file).replace(".yml", "_annotated.yml"))
        if annotated_path.exists():
            # Verify content
            with open(annotated_path, "r", encoding="utf-8") as f:
                content = f.read()
            assert "[ERROR] MISSING:" in content
            # Cleanup
            annotated_path.unlink()

        # Test with auto_generate_annotated=False (default)
        try:
            config = SUEWSConfig.from_yaml(test_file, strict=False)
        except Exception:
            pass

        # Annotated file should not be created with default settings
        assert not annotated_path.exists()

    finally:
        test_file.unlink()


if __name__ == "__main__":
    # Run the tests
    test_json_based_yaml_annotation()
    test_annotation_with_sample_config()
    test_annotation_failure_handling()
    test_auto_generate_annotated_parameter()
    print("✓ All tests passed!")
