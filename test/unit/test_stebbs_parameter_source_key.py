"""The raw-mapping STEBBS reader honours the public ``parameter_source`` key.

``parameter_source`` is the public spelling of the STEBBS ``parameters`` leaf,
and the bundled sample writes it. ``collect_science_suggestions`` called on a
raw mapping read only ``parameters``, so ``parameter_source: provided`` was
taken as the default source and the window-to-wall cleanup proposed fixes that
``parameters: provided`` does not (gh#2668).

Verifies:
- ``collect_science_suggestions`` returns the same suggestions for every
  spelling of the ``provided`` source, under either key;
- it returns the same, non-empty, cleanup for ``default`` under either key;
- ``get_stebbsmethod_value`` reads the public key, alone or beside ``enabled``.
"""

from __future__ import annotations

import pytest

from supy._env import trv_supy_module
from supy.data_model.core._yaml_io import safe_load_yaml
from supy.data_model.validation.core.yaml_helpers import get_stebbsmethod_value
from supy.data_model.validation.pipeline.science_checks import collect_science_suggestions

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID"),
]

_RULE_ID = "wwr_wall_window_cleanup"

# Each entry is (key, value) for the STEBBS parameter source.
_PROVIDED_FORMS = {
    "public_name": ("parameter_source", "provided"),
    "public_wrapped_name": ("parameter_source", {"value": "provided"}),
    "public_code": ("parameter_source", 2),
    "internal_name": ("parameters", "provided"),
    "internal_wrapped_name": ("parameters", {"value": "provided"}),
    "internal_code": ("parameters", 2),
}


def _all_glass_config(key: str, value) -> dict:
    """Return the bundled all-glass STEBBS sample with the source under ``key``.

    STEBBS is on, the window-to-wall ratio is 1, and the parameter source is
    written once, under ``key``.
    """
    sample = trv_supy_module / "sample_data" / "sample_config.yml"
    config = safe_load_yaml(sample.read_text(encoding="utf-8"))
    stebbs = config["model"]["physics"]["stebbs"]
    stebbs["enabled"] = True
    stebbs.pop("parameter_source", None)
    stebbs.pop("parameters", None)
    stebbs[key] = value
    archetype = config["sites"][0]["properties"]["building_archetype"]
    archetype["ratio_window_to_wall"] = {"value": 1.0}
    return config


def _suggestions(key: str, value) -> list:
    return collect_science_suggestions(
        _all_glass_config(key, value), "2012-01-01", 2012
    )


@pytest.mark.parametrize("form", sorted(_PROVIDED_FORMS))
def test_provided_source_gives_the_same_suggestions_under_either_key(form):
    """Every spelling of ``provided`` proposes what ``parameters: provided`` does."""
    expected = _suggestions("parameters", "provided")
    actual = _suggestions(*_PROVIDED_FORMS[form])

    assert actual == expected
    assert not [item for item in actual if item.rule_id == _RULE_ID]


def test_default_source_gives_the_same_cleanup_under_either_key():
    """The default source still proposes the cleanup, whichever key names it."""
    public = _suggestions("parameter_source", "default")
    internal = _suggestions("parameters", "default")

    assert public == internal
    assert [item for item in public if item.rule_id == _RULE_ID], (
        "the cleanup proposed nothing; the case no longer exercises it"
    )


def test_stebbsmethod_reader_reads_the_public_key():
    """The composed STEBBS method follows ``parameter_source`` like ``parameters``."""
    enabled = {"value": True}
    assert (
        get_stebbsmethod_value({
            "stebbs": {"enabled": enabled, "parameter_source": "provided"}
        })
        == 2
    )
    assert (
        get_stebbsmethod_value({
            "stebbs": {"enabled": enabled, "parameter_source": {"value": "default"}}
        })
        == 1
    )
    # A block holding only the public key is the nested block, switched off.
    assert get_stebbsmethod_value({"stebbs": {"parameter_source": "provided"}}) == 0
