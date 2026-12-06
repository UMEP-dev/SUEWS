"""The YAML converter as the field-name ledger's first reader (#2690).

The converter's upgrade step takes its field renames from the ledger
(``supy.data_model.core.field_names``) instead of rename tables of its own.
The oracle is differential: every released sample configuration, taken from
its release tag's tree, is upgraded by the converter in this checkout, and the
result must equal byte for byte what the converter it replaced produced
(``test/fixtures/release_configs/upgraded``, written by
``scripts/data_model/upgrade_release_fixtures.py`` before the switch), and the
loader must accept it.
"""

import hashlib
import json
from pathlib import Path

import pytest

from supy.data_model.core.config import SUEWSConfig
from supy.util.converter.yaml_upgrade import upgrade_yaml

pytestmark = [pytest.mark.unit, pytest.mark.contract("C-MIGRATE")]

_RELEASES = Path(__file__).parents[1] / "fixtures" / "release_configs"
_UPGRADED = _RELEASES / "upgraded"
_MANIFEST = json.loads((_UPGRADED / "manifest.json").read_text(encoding="utf-8"))
_TAGS = tuple(_MANIFEST["releases"])


def test_every_release_tag_with_a_sample_is_pinned():
    """The manifest covers the five formal releases that ship a YAML sample."""
    assert _TAGS == ("2025.10.15", "2025.11.20", "2026.1.28", "2026.4.3", "2026.6.5")
    assert {path.stem for path in _UPGRADED.glob("*.yml")} == set(_TAGS)


@pytest.mark.parametrize("tag", _TAGS)
def test_the_release_fixture_is_the_tag_tree_sample(tag):
    """Each input is the sample from the release tag's tree, by its hash."""
    released = (_RELEASES / f"{tag}.yml").read_bytes()
    expected = _MANIFEST["releases"][tag]["sample_sha256"]
    assert hashlib.sha256(released).hexdigest() == expected


@pytest.mark.parametrize("tag", _TAGS)
def test_the_converter_reproduces_the_pinned_upgrade(tag, tmp_path):
    """Upgrading the release sample gives the pinned output, byte for byte."""
    out = tmp_path / f"{tag}.yml"
    upgrade_yaml(_RELEASES / f"{tag}.yml", out, from_ver=tag)
    assert out.read_bytes() == (_UPGRADED / f"{tag}.yml").read_bytes()


@pytest.mark.parametrize("tag", _TAGS)
def test_the_loader_accepts_the_pinned_upgrade(tag):
    """The pinned upgrade of every release loads under the current schema."""
    SUEWSConfig.from_yaml(_UPGRADED / f"{tag}.yml")
