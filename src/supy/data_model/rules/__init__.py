"""The rules that a configuration has to meet, one file for each subject.

To add a rule, add a ``Rule`` to the file of its subject (``core.rule`` describes its
parts). Nothing else is needed: the rules are judged in any order, and a rule needs to
know nothing of the others. A new file is also named here and in ``meson.build``.

Values are named from the site, as in the configuration file under ``properties``:
``z``, ``land_cover.bldgs.bldgh``. A calculated value is named the same way, by the
block that it belongs to: ``canopy_height``, ``land_cover.area_total``. The values at
the start of the run have ``initial_states`` in front:
``initial_states.paved.soilstore``.

A rule that holds for every surface may stand in ``rules`` of the class that the
surfaces share, and is then judged for each. Its names count from that class; its
examples are named from the site like all others.

Try a rule, with its examples and the report that a user gets::

    python -m supy.data_model.validation.rule_check --rule NAME
"""

from . import forcing_height, land_cover, roughness, vertical_layers

__all__ = ["RULES"]

RULES = (  # ruff: ignore[non-empty-init-module]
    *forcing_height.RULES,
    *land_cover.RULES,
    *roughness.RULES,
    *vertical_layers.RULES,
)
