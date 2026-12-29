"""The rules that a configuration has to meet, as data, one file for each subject.

A rule gets here in one way: somebody asks for it on the form for a check, confirms
the review sheet that comes back (``validation.review_sheet``), and the block on that
sheet goes into the file of its subject unchanged. ``core.rule_file`` describes the
entries of a block, and ``scripts/lint/check_confirmed_rules.py`` refuses a rule that
differs from its sheet. The rules are judged in any order, and a rule needs to know
nothing of the others. A new file is also named in ``meson.build``.

Values are named from the site, as in the configuration file under ``properties``:
``z``, ``land_cover.bldgs.bldgh``. A calculated value is named the same way, by the
block that it belongs to: ``canopy_height``, ``land_cover.area_total``. The values at
the start of the run have ``initial_states`` in front:
``initial_states.paved.soilstore``. With ``surface`` in the place of a surface, as in
``land_cover.surface.sfr``, a rule is judged for each surface that has the value; its
examples name the surfaces.

Try a rule, with its examples and the report that a user gets::

    python -m supy.data_model.validation.rule_check --rule NAME
"""

from importlib.resources import files

from ..core.rule_file import read_rules

__all__ = ["RULES"]

RULES = read_rules(files(__name__))  # ruff: ignore[non-empty-init-module]
