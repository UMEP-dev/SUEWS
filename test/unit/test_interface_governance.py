"""Tests for forcing/output version ownership."""

import pytest

from supy.data_model.forcing.version import (
    CURRENT_FORCING_VERSION,
    FORCING_VERSIONS,
)
from supy.data_model.output.version import CURRENT_OUTPUT_VERSION, OUTPUT_VERSIONS

pytestmark = [pytest.mark.unit, pytest.mark.contract("C-SCHEMA")]


def test_forcing_and_output_have_initial_releases() -> None:
    assert CURRENT_FORCING_VERSION == "2.1.0"
    assert list(FORCING_VERSIONS) == ["1.0.0", "1.1.0", "1.2.0", "2.0.0", "2.1.0"]
    assert all(digest.startswith("sha256:") for digest in FORCING_VERSIONS.values())
    assert CURRENT_OUTPUT_VERSION == "8.0.0-dev.1"
    assert list(OUTPUT_VERSIONS) == ["1.0.0", "1.1.0", "1.1.1", "1.1.2", "1.1.3", "1.1.6", "1.1.7", "1.1.8", "1.1.9", "2.0.0", "2.1.0", "3.0.0", "3.1.0", "3.1.1", "4.0.0", "4.0.1", "5.0.0", "6.0.0", "7.0.0", "8.0.0-dev.1"]
    assert OUTPUT_VERSIONS["1.0.0"].startswith("sha256:")
    assert OUTPUT_VERSIONS["1.1.0"].startswith("sha256:")
    assert OUTPUT_VERSIONS["1.1.1"].startswith("sha256:")
    assert OUTPUT_VERSIONS["1.1.2"].startswith("sha256:")
    assert OUTPUT_VERSIONS["1.1.3"].startswith("sha256:")
    assert OUTPUT_VERSIONS["1.1.6"].startswith("sha256:")
    assert OUTPUT_VERSIONS["1.1.7"].startswith("sha256:")
    assert OUTPUT_VERSIONS["1.1.8"].startswith("sha256:")
    assert OUTPUT_VERSIONS["1.1.9"].startswith("sha256:")
    assert OUTPUT_VERSIONS["2.0.0"].startswith("sha256:")
    assert OUTPUT_VERSIONS["2.1.0"].startswith("sha256:")
    assert OUTPUT_VERSIONS["3.0.0"].startswith("sha256:")
    assert OUTPUT_VERSIONS["3.1.0"].startswith("sha256:")
    assert OUTPUT_VERSIONS["3.1.1"].startswith("sha256:")
    assert OUTPUT_VERSIONS["4.0.0"].startswith("sha256:")
    assert OUTPUT_VERSIONS["4.0.1"].startswith("sha256:")
    assert OUTPUT_VERSIONS["5.0.0"].startswith("sha256:")
    assert OUTPUT_VERSIONS["6.0.0"].startswith("sha256:")
    assert OUTPUT_VERSIONS["7.0.0"].startswith("sha256:")
    assert OUTPUT_VERSIONS["8.0.0-dev.1"].startswith("sha256:")


def test_forcing_and_output_own_separate_version_histories() -> None:
    assert FORCING_VERSIONS is not OUTPUT_VERSIONS
