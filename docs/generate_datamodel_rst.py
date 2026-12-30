"""
SUEWS Data Model RST Generator.

This script generates reStructuredText (.rst) files for the SUEWS Pydantic data models.
It uses the doc_utils module to extract model documentation as JSON, then formats it as RST.

To run this script, navigate to the `docs/` directory and execute:
    python generate_datamodel_rst.py
"""

import argparse
import json
from pathlib import Path
import re
import sys
from typing import Any, ClassVar

# Try to import supy directly (if installed via make dev)
# Fall back to sys.path manipulation if not installed
PROJECT_ROOT = Path(__file__).resolve().parent.parent

try:
    from supy.data_model.core.field_names import bridge_columns
    from supy.data_model.core.physics_families import (
        MODEL_PHYSICS_ENUM_FIELDS,
        STEBBS_PHYSICS_ENUM_FIELDS,
    )
    from supy.data_model.core.physics_written import (
        WRITTEN_FORMS,
        option_text,
        readable_forms,
    )
    from supy.data_model.core.unit_metadata import resolve_conditional_unit_case
    from supy.data_model.doc_utils import ModelDocExtractor
except ImportError:
    # If supy is not installed, add src to path for development
    SRC_PATH = PROJECT_ROOT / "src"
    sys.path.insert(0, str(SRC_PATH))
    from supy.data_model.core.field_names import bridge_columns
    from supy.data_model.core.physics_families import (
        MODEL_PHYSICS_ENUM_FIELDS,
        STEBBS_PHYSICS_ENUM_FIELDS,
    )
    from supy.data_model.core.physics_written import (
        WRITTEN_FORMS,
        option_text,
        readable_forms,
    )
    from supy.data_model.core.unit_metadata import resolve_conditional_unit_case
    from supy.data_model.doc_utils import ModelDocExtractor

try:
    from supy.data_model.validation.required_fields import required_when
except ImportError:
    # The installed supy predates the conditionally-required field registry.
    # Degrade to the wording used for parameters whose requirement nothing
    # records, rather than aborting the whole docs build, but say so plainly:
    # silently shipping pages that omit the conditions is the failure mode this
    # registry exists to end.
    print(
        "WARNING: the installed supy has no conditionally-required field "
        "registry, so requirement conditions will be omitted from the "
        "generated configuration reference. Rebuild supy from this checkout "
        "(make dev) to include them.",
        file=sys.stderr,
    )

    def required_when(model_name: str, field_name: str) -> str:
        """Fall back to recording no condition."""
        return ""

try:
    from supy.data_model.validation.derived_fields import derived_default
except ImportError:
    print(
        "WARNING: the installed supy has no derived-default field registry, "
        "so runtime-derived defaults will be omitted from the generated "
        "configuration reference. Rebuild supy from this checkout (make dev) "
        "to include them.",
        file=sys.stderr,
    )

    def derived_default(model_name: str, field_name: str) -> str:
        """Fall back to recording no runtime derivation."""
        return ""

try:
    from supy.data_model.validation.derived_fields import unused_when_omitted
except ImportError:
    print(
        "WARNING: the installed supy has no registry of fields unused when "
        "omitted, so those fields will be documented as unchecked inputs in "
        "the generated configuration reference. Rebuild supy from this "
        "checkout (make dev) to include them.",
        file=sys.stderr,
    )

    def unused_when_omitted(model_name: str, field_name: str) -> str:
        """Fall back to recording no field as unused when omitted."""
        return ""


# Every parameter entry carries one "Status" line:
# required by its type, required under a condition the validation layer
# records (see supy.data_model.validation.required_fields), optional because a
# literal or runtime-derived default exists or because the model does not read
# the omitted value (see supy.data_model.validation.derived_fields), or without
# a default and unchecked.
STATUS_LABEL = "Status"
STATUS_REQUIRED = "Required"
STATUS_REQUIRED_WHEN = "Required when {condition}"
STATUS_DERIVED = "Optional; derived from {source}"
STATUS_UNUSED_WHEN_OMITTED = "Optional; {reason}"
STATUS_OPTIONAL = "Optional"
# A parameter with no default that no validator checks. Such parameters are
# declared Optional only so that a partial configuration still loads, which is
# not the same as the parameter being optional to the science, so the status
# does not call them optional: it says what is certain and asks for a value.
STATUS_NO_DEFAULT = "No default; not checked by the validator - supply a value"


SOURCE_HEADER = (
    ":doc-source: generated\n:doc-generator: docs/generate_datamodel_rst.py\n\n"
)


def _condition_lines(relationships: dict) -> list[str]:
    """Return the "Read when" line for a field, if it has one."""
    lines: list[str] = []
    read_when = relationships.get("read_when")
    if read_when:
        lines.append(
            f"      **Read when:** {read_when} (where the model may read it:"
            " this field's own condition; the blocks that hold it add theirs)"
        )
        lines.append("")
    return lines


# The options a configuration file gives by name, by the model declaring them.
PHYSICS_OPTIONS = {
    "ModelPhysics": MODEL_PHYSICS_ENUM_FIELDS,
    "StebbsPhysics": STEBBS_PHYSICS_ENUM_FIELDS,
}


def _written_options(field_doc: dict[str, Any], model_name: str) -> list[dict]:
    """Give each physics option its written form, leaving out refused ones."""
    field = field_doc["name"]
    if field not in PHYSICS_OPTIONS.get(model_name, ()):
        return field_doc["options"]
    readable = readable_forms(field)
    return [
        {**option, "written": option_text(field, int(option["value"]))}
        for option in field_doc["options"]
        if int(option["value"]) in readable
    ]


def _written_default(field_doc: dict[str, Any], model_name: str) -> str | None:
    """Return the written form of a physics option's default, if it has one."""
    field = field_doc.get("name", "")
    default = field_doc.get("default")
    if isinstance(default, dict):
        default = default.get("value")
    if field not in PHYSICS_OPTIONS.get(model_name, ()) or default is None:
        return None
    return option_text(field, default)


class RSTGenerator:
    """Generate RST documentation from extracted model documentation."""

    LAYER_CONVENTION_MODELS = frozenset(
        {
            "ThermalLayers",
            "VerticalLayers",
            "RoofLayer",
            "WallLayer",
            "ModelPhysics",
        }
    )

    RELATIONSHIP_REF_TARGETS = frozenset(
        {
            "net_radiation",
            "emissions",
            "storage_heat",
            "ohm_inc_qf",
            "roughness_length_momentum",
            "roughness_length_heat",
            "stability",
            "soil_moisture",
            "roughness_sublayer",
            "roughness_sublayer_level",
            "surface_conductance",
            "snow_use",
            "stebbs",
        }
    )

    # Keep the existing page fragments. Qualify these links because stebbs
    # occurs on both the site and physics pages and is also a page title.
    RELATIONSHIP_OPTION_TARGETS: ClassVar[dict[str, str]] = {
        "stebbs": "modelphysics.stebbs",
        "stebbs.capacitance": "stebbsphysics.capacitance",
    }

    # Public YAML aliases whose name differs from the backing Pydantic field.
    # Registered via `:aliases:` on `.. input:option::` so Sphinx search and
    # `:input:option:` cross-references resolve directly to the backing field.
    PUBLIC_OPTION_ALIASES: ClassVar[dict[tuple[str, str], tuple[str, ...]]] = {
        ("ModelPhysics", "laimethod"): ("leaf_area_index",),
        ("ModelPhysics", "snow_use"): ("snow",),
        ("ModelPhysics", "ohm_inc_qf"): ("storage_heat.ohm.include_qf",),
    }

    def __init__(self, doc_data: dict[str, Any]):
        """
        Initialize the RST generator with extracted documentation data.

        Args:
            doc_data: Dictionary containing model documentation from ModelDocExtractor
        """
        self.doc_data = doc_data
        self.models = doc_data.get("models", {})
        self.hierarchy = doc_data.get("hierarchy", {})
        self.metadata = doc_data.get("metadata", {})

    def generate_all_rst(
        self, output_dir: Path, mode: str = "production", style: str = "collapsible"
    ) -> None:
        """
        Generate RST files for all models.

        Args:
            output_dir: Directory to write RST files to
            mode: "preview" or "production" mode
            style: Style to use in production mode ("simple", "dropdown", "compact", "tabbed", "hybrid")
        """
        output_dir.mkdir(parents=True, exist_ok=True)

        # Generate RST for each model
        for model_name, model_doc in self.models.items():
            if model_doc.get("circular_ref"):
                continue  # Skip circular references

            rst_content = self._format_model(model_name, model_doc)
            rst_file = output_dir / f"{model_name.lower()}.rst"

            with open(rst_file, "w", encoding="utf-8") as f:
                f.write(SOURCE_HEADER + rst_content)

            print(f"Generated: {rst_file}")

        # Define style generators mapping
        style_generators = {
            "simple": self._generate_index_simple,
            "compact": self._generate_index_compact,
            "dropdown": self._generate_index_dropdown,
            "tabbed": self._generate_index_tabs,
            "hybrid": self._generate_index_hybrid,
        }

        if mode == "preview":
            # Preview mode: Generate navigation page with links to all styles
            index_content = self._generate_preview_index()
            index_file = output_dir / "index.rst"
            with open(index_file, "w", encoding="utf-8") as f:
                f.write(SOURCE_HEADER + index_content)
            print(f"Generated: {index_file} (preview navigation)")

            # Generate all style variations
            for style_name, generator_func in style_generators.items():
                style_content = generator_func()
                style_file = output_dir / f"index-{style_name}.rst"
                with open(style_file, "w", encoding="utf-8") as f:
                    f.write(SOURCE_HEADER + style_content)
                print(f"Generated: {style_file}")

        else:
            # Production mode: Generate only the chosen style as main index

            index_content = style_generators[style]()
            index_file = output_dir / "index.rst"
            with open(index_file, "w", encoding="utf-8") as f:
                f.write(SOURCE_HEADER + index_content)
            print(f"Generated: {index_file} (production, style: {style})")

        print(f"\nGenerated {len(self.models)} RST files + index in {output_dir}")
        print(f"Total fields documented: {self.metadata.get('total_fields', 0)}")

    def _format_model(self, model_name: str, model_doc: dict[str, Any]) -> str:
        """Format a single model as RST."""
        lines = []

        # Add orphan directive for utility models not in toctree (see GH#984)
        if model_name in {"RefValue", "Reference"}:
            lines.append(":orphan:")
            lines.append("")

        # Add meta tags
        lines.extend(self._format_meta_tags(model_name, model_doc))

        # Add reference label and index
        lines.extend(self._format_reference_and_index(model_name))

        # Add title
        title = model_doc.get("title", model_name)
        lines.append(title)
        lines.append("=" * len(title))
        lines.append("")

        # Add description
        description = model_doc.get("description", "")
        if description:
            lines.append(description)
            lines.append("")

        if model_name in self.LAYER_CONVENTION_MODELS:
            lines.extend(
                [
                    ".. seealso::",
                    "",
                    "   See :ref:`layer_conventions` for facet orientation, "
                    "material-layer ordering, and the methods that use each property.",
                    "",
                ]
            )

        if any(field.get("examples") for field in model_doc.get("fields", [])):
            lines.extend([
                ".. note::",
                "",
                "   Example values below are parameter choices compiled in the "
                "SUEWS parameter database, which is being prepared for publication. "
                "Until its release, the cited studies provide the supporting "
                "evidence. These values are not defaults or recommendations; "
                "select or calibrate values for the site.",
                "",
            ])

        if model_name == "ModelPhysics":
            lines.extend(self._format_modelphysics_selector_guide())

        if model_name == "WaterDistribution":
            lines.extend(self._format_waterdistribution_guide())

        # Add fields directly; the page and option directives already provide
        # the necessary structure, so a generic "Parameters" label is redundant.
        if model_doc.get("fields"):
            for field_doc in model_doc["fields"]:
                lines.extend(self._format_field(field_doc, model_name))
                lines.append("")  # Blank line between fields

        return "\n".join(lines)

    @staticmethod
    def _format_modelphysics_selector_guide() -> list[str]:
        """Format public ModelPhysics selector families.

        The generated field list below is extracted from the Pydantic model.
        This guide documents the public YAML shapes accepted by the validators,
        including aliases and nested forms that fold to the long-standing
        DataFrame / Fortran method columns.
        """
        return [
            ".. rubric:: Public selector forms",
            "",
            "A name can also be given as ``{value: CN98}``, with an optional "
            "``ref`` beside it. Numeric codes are refused; ``suews convert`` "
            "rewrites them. "
            "The forms below are the public YAML names and nested families accepted "
            "by the configuration validators; they are folded to the existing "
            "method-code fields before SUEWS runs. Registered selector tokens are "
            "case-insensitive; citation-style choices are shown in their preferred "
            "case.",
            "",
            ".. rubric:: Method dependency graph",
            "",
            "The main method interactions are:",
            "",
            "- :input:option:`snow_use` -> :input:option:`net_radiation` -> :input:option:`storage_heat` -> ``energy_balance``",
            "- :input:option:`emissions` -> :input:option:`ohm_inc_qf` -> :input:option:`storage_heat`",
            "- :input:option:`storage_heat` -> :input:option:`stebbs <modelphysics.stebbs>` -> :input:option:`stebbs.capacitance <stebbsphysics.capacitance>`",
            "- :input:option:`roughness_length_momentum` -> :input:option:`roughness_length_heat` -> :input:option:`stability` -> :input:option:`roughness_sublayer` -> :input:option:`roughness_sublayer_level` -> :input:option:`surface_conductance`",
            "",
            "Conditional compatibility checks enforce the critical branches: EHC "
            "and STEBBS storage heat require SPARTACUS net radiation, STEBBS "
            "storage heat also requires STEBBS enabled, and non-default STEBBS "
            "capacitance choices require the STEBBS branch.",
            "",
            ".. list-table:: Net radiation",
            "   :header-rows: 1",
            "   :widths: 30 35 35",
            "",
            "   * - Public path",
            "     - Choices",
            "     - Notes",
            "   * - :input:option:`net_radiation`",
            "     - ``forcing`` / ``observed``; nested ``narp``; nested ``spartacus``",
            "     - Selects observed net all-wave radiation, or a nested NARP/SPARTACUS form.",
            "   * - :input:option:`net_radiation.narp.ldown <net_radiation>`",
            "     - ``observed``; ``cloud``; ``air``",
            "     - Longwave-down source for NARP.",
            "   * - :input:option:`net_radiation.narp.variant <net_radiation>`",
            "     - ``standard``; ``surface``; ``zenith``",
            "     - Optional NARP variant; ``standard`` is the default.",
            "   * - :input:option:`net_radiation.spartacus.ldown <net_radiation>`",
            "     - ``observed``; ``cloud``; ``air``",
            "     - Longwave-down source for SPARTACUS-Surface.",
            "",
            ".. list-table:: Emissions",
            "   :header-rows: 1",
            "   :widths: 30 35 35",
            "",
            "   * - Public path",
            "     - Choices",
            "     - Notes",
            "   * - :input:option:`emissions.heat <emissions>`",
            "     - ``observed``; ``L11``; ``J11``; ``L11_UPDATED``; ``stebbs``",
            "     - Observed and STEBBS heat require both CO2 axes to be ``none``.",
            "   * - :input:option:`emissions.co2.anthropogenic <emissions>`",
            "     - ``none``; ``qf_linked``; ``detailed``",
            "     - Anthropogenic CO2 branch; use ``none`` only when biogenic is also ``none``.",
            "   * - :input:option:`emissions.co2.biogenic <emissions>`",
            "     - ``none``; ``rectangular``; ``bellucco_local``; ``bellucco_general``; ``conductance``",
            "     - Biogenic CO2 family; a family requires anthropogenic ``qf_linked`` or ``detailed``.",
            "",
            "``emissions.heat: stebbs`` supplies anthropogenic heat flux calculated by the",
            "building energy model STEBBS. The building surface fraction scales this flux",
            "from building footprint to grid area. It requires ``storage_heat: stebbs``,",
            "an enabled STEBBS model, and SPARTACUS net radiation.",
            "",
            ".. list-table:: Storage heat",
            "   :header-rows: 1",
            "   :widths: 30 35 35",
            "",
            "   * - Public path",
            "     - Choices",
            "     - Notes",
            "   * - :input:option:`storage_heat`",
            "     - ``observed``; ``ohm``; ``ehc``; ``dyohm``; ``stebbs``; ``dyohm_building``",
            "     - Storage heat source or model family.",
            "   * - :input:option:`storage_heat.ohm.include_qf <ohm_inc_qf>`",
            "     - ``true`` / ``false``; ``include`` / ``exclude``",
            "     - Public home for the OHM QF-inclusion switch.",
            "",
            ".. list-table:: Observed/modelled source selectors",
            "   :header-rows: 1",
            "   :widths: 30 35 35",
            "",
            "   * - Public path",
            "     - Choices",
            "     - Notes",
            "   * - :input:option:`soil_moisture`",
            "     - ``modelled``; ``observed``",
            "     - Selects water-balance SMD or forcing-file soil moisture.",
            "   * - :input:option:`water_use`",
            "     - ``modelled``; ``observed``",
            "     - Selects modelled irrigation/water use or forcing-file values.",
            "   * - :input:option:`leaf_area_index <laimethod>`",
            "     - ``observed``; ``modelled``",
            "     - Public alias for the LAI method selector.",
            "   * - :input:option:`frontal_area_index`",
            "     - ``observed``; ``modelled``",
            "     - Selects observed or modelled frontal area index.",
            "   * - :input:option:`snow <snow_use>`",
            "     - ``disabled``; ``enabled``",
            "     - Public alias for the snow-process switch.",
            "",
            ".. warning::",
            "",
            "   ``frontal_area_index: modelled`` is retained for compatibility, "
            "but its building estimate uses grid-cell area as a horizontal length "
            "scale. It is therefore resolution-dependent and can become very small "
            "on coarse grids.",
            "",
            "   Building surface fraction alone does not determine building FAI. "
            "For idealised square buildings, :math:`\\lambda_f = \\lambda_p H / b`; "
            "the same plan-area fraction can represent many narrow buildings or a "
            "few wide ones. Use ``observed`` with morphology-derived FAI for "
            "coarse-grid applications. A replacement closure needs a validated "
            "additional geometry measure; SUEWS does not assume a universal "
            "building width (:cite:t:`GO99UrbanForm`).",
            "",
            ".. list-table:: Other method selectors",
            "   :header-rows: 1",
            "   :widths: 30 35 35",
            "",
            "   * - Public path",
            "     - Choices",
            "     - Notes",
            "   * - :input:option:`roughness_length_momentum`",
            "     - ``fixed``; ``variable``; ``macdonald`` / ``M98``; ``lambdap_dependent`` / ``GO99``",
            "     - Momentum roughness-length method.",
            "   * - :input:option:`roughness_length_heat`",
            "     - ``brutsaert`` / ``B82``; ``kawai`` / ``K09``; ``voogt_grimmond`` / ``VG00``; ``kanda`` / ``K07``; ``adaptive``",
            "     - Heat roughness-length method.",
            "   * - :input:option:`stability`",
            "     - ``hoegstrom``; ``CN98``; ``BH71``",
            "     - Atmospheric stability correction method.",
            "   * - :input:option:`roughness_sublayer`",
            "     - ``MOST``; ``HF08``; ``variable``",
            "     - Roughness sublayer treatment. ``HF08`` is the Harman and "
            "Finnigan (2007, 2008) scheme. Names match case-insensitively.",
            "   * - :input:option:`roughness_sublayer_level`",
            "     - ``none``; ``basic``; ``detailed``",
            "     - Roughness sublayer detail level.",
            "   * - :input:option:`surface_conductance`",
            "     - ``J11``; ``W16``",
            "     - Surface conductance method.",
            "",
            ".. list-table:: STEBBS",
            "   :header-rows: 1",
            "   :widths: 30 35 35",
            "",
            "   * - Public path",
            "     - Choices",
            "     - Notes",
            "   * - :input:option:`stebbs.enabled <stebbsphysics.enabled>`",
            "     - ``false``; ``true``",
            "     - Master STEBBS switch.",
            "   * - :input:option:`stebbs.capacitance <stebbsphysics.capacitance>`",
            "     - ``default``; ``provided``; ``parameterise``",
            "     - Reading/STEBBS public selector name for the RC-method choice.",
            "   * - :input:option:`stebbs.setpoint <stebbsphysics.setpoint>`",
            "     - ``constant``; ``dependent``; ``scheduled``",
            "     - Space-heating/cooling setpoint method.",
            "   * - :input:option:`stebbs.same_albedo_wall <stebbsphysics.same_albedo_wall>`; :input:option:`stebbs.same_albedo_roof <stebbsphysics.same_albedo_roof>`",
            "     - ``disabled``; ``enabled``",
            "     - Wall and roof albedo assumptions.",
            "   * - :input:option:`stebbs.same_emissivity_wall <stebbsphysics.same_emissivity_wall>`; :input:option:`stebbs.same_emissivity_roof <stebbsphysics.same_emissivity_roof>`",
            "     - ``disabled``; ``enabled``",
            "     - Wall and roof emissivity assumptions.",
            "",
            ".. note::",
            "",
            "   The generated parameter list below still includes implementation field "
            "   names where they differ from public aliases. In user YAML, prefer "
            "   :input:option:`leaf_area_index <laimethod>` over :input:option:`laimethod`, "
            "   :input:option:`snow <snow_use>` over :input:option:`snow_use`, and "
            "   :input:option:`storage_heat.ohm.include_qf <ohm_inc_qf>` over flat "
            "   :input:option:`ohm_inc_qf`.",
            "",
        ]

    @staticmethod
    def _format_waterdistribution_guide() -> list[str]:
        """Format a worked YAML example and cross-reference for WaterDistribution."""
        return [
            ".. seealso::",
            "",
            "   See :ref:`waterdist_yaml_rules` for migration from legacy "
            "nine-column tables, active vs. inactive surface rules "
            "(``sfr > 0`` vs. ``sfr == 0``), load-time zero normalisation, "
            "and post-load validation before engine execution.",
            "",
            ".. rubric:: Worked example (active paved surface)",
            "",
            "An active ``paved`` surface (impervious) routing 98% of drainage "
            "to ``to_runoff`` and 2% to ``to_grass`` supplies its seven "
            "applicable destinations and omits inapplicable ``to_paved`` and "
            "``to_soilstore``:",
            "",
            ".. code-block:: yaml",
            "",
            "   sites:",
            "     - name: ExampleSite",
            "       properties:",
            "         land_cover:",
            "           paved:",
            "             sfr:",
            "               value: 0.43",
            "             waterdist:",
            "               to_bldgs:",
            "                 value: 0.0",
            "               to_dectr:",
            "                 value: 0.0",
            "               to_evetr:",
            "                 value: 0.0",
            "               to_grass:",
            "                 value: 0.02",
            "               to_bsoil:",
            "                 value: 0.0",
            "               to_water:",
            "                 value: 0.0",
            "               to_runoff:",
            "                 value: 0.98",
            "",
            "At YAML or model load, an explicit ``0.0`` in an inapplicable "
            "slot such as ``to_soilstore: {value: 0.0}`` on ``paved`` is "
            "normalised to absent (``None``) while preserving ``to_runoff: "
            "0.98``. Non-zero or invalid inapplicable values fail at load, "
            "and post-load live mutations introducing inapplicable slots "
            "(including ``0.0``) or raising ``sfr`` from ``0`` to ``> 0`` "
            "without applicable destinations fail before engine execution.",
            "",
        ]

    @staticmethod
    def _format_meta_tags(model_name: str, model_doc: dict[str, Any]) -> list[str]:
        """Format meta tags for SEO."""
        title = model_doc.get("title", model_name)
        return [
            ".. meta::",
            f"   :description: SUEWS YAML configuration for {title.lower()} parameters",
            f"   :keywords: SUEWS, YAML, {model_name.lower()}, parameters, configuration",
            "",
        ]

    @staticmethod
    def _format_reference_and_index(model_name: str) -> list[str]:
        """Format reference label and index entries."""
        return [
            f".. _{model_name.lower()}:",
            "",
            ".. index::",
            f"   single: {model_name} (YAML parameter)",
            f"   single: YAML; {model_name}",
            "",
        ]

    @staticmethod
    def _add_field_index_entries(
        field_name: str, model_name: str, legacy_name: str | None = None
    ) -> list[str]:
        """Add index entries for a field.

        Args:
            field_name: Name of the field
            model_name: Name of the containing model
            legacy_name: Most recent legacy YAML name that resolves to the field

        Returns
        -------
            List of RST lines for index entries
        """
        lines = [
            ".. index::",
            f"   single: {field_name} (YAML parameter)",
            f"   single: {model_name}; {field_name}",
        ]
        if legacy_name:
            lines.append(f"   single: {legacy_name} (legacy YAML parameter)")
        lines.append("")

        # Add reference label for physics method fields with relationships
        if field_name in RSTGenerator.RELATIONSHIP_REF_TARGETS or field_name in {
            bridge_columns("ModelPhysics")["stability"],
            bridge_columns("ModelPhysics")["roughness_sublayer"],
            bridge_columns("ModelPhysics")["roughness_sublayer_level"],
            bridge_columns("ModelPhysics")["surface_conductance"],
        }:
            lines.append(f".. _{field_name}:")
            lines.append("")

        return lines

    @classmethod
    def _format_relationship_targets(cls, targets: list[str]) -> str:
        """Link documented options and labels, leaving other targets as literals."""
        refs = []
        for target in targets:
            if target in cls.RELATIONSHIP_OPTION_TARGETS:
                option = cls.RELATIONSHIP_OPTION_TARGETS[target]
                refs.append(f":input:option:`{target} <{option}>`")
            elif target in cls.RELATIONSHIP_REF_TARGETS:
                refs.append(f":ref:`{target} <{target}>`")
            else:
                refs.append(f"``{target}``")
        return ", ".join(refs)

    @staticmethod
    def _format_field_description(field_doc: dict[str, Any]) -> list[str]:
        """Format the description section of a field.

        Args:
            field_doc: Field documentation dictionary

        Returns
        -------
            List of RST lines for the description
        """
        lines = []
        description = field_doc.get("description", "")

        if description:
            # Parse for method options if present
            if field_doc.get("options") and "Options:" in description:
                main_desc = description.split("Options:", 1)[0].strip()
                lines.append(f"   {main_desc}")
            else:
                lines.append(f"   {description}")
            lines.append("")

        return lines

    @staticmethod
    def _format_ref_value_hint(
        field_name: str, field_doc: dict[str, Any], type_info: dict[str, Any]
    ) -> list[str]:
        """Format YAML structure hint for RefValue types.

        Args:
            field_name: Name of the field
            field_doc: Field documentation dictionary
            type_info: Type information dictionary

        Returns
        -------
            List of RST lines for RefValue hint
        """
        if not type_info.get("is_ref_value"):
            return []

        lines = []
        nested_model = field_doc.get("nested_model")

        if nested_model:
            lines.extend([
                "   In YAML, this is typically specified using a ``value`` key, e.g.: ",
                f"   ``{field_name}: {{value: ...}}``.",
                "   The structure of this ``value`` is detailed in the linked section below.",
                "",
            ])
        else:
            type_str = field_doc.get("type", "...")
            lines.extend([
                "   In YAML, this is typically specified using a ``value`` key, e.g.: ",
                f"   ``{field_name}: {{value: {type_str}}}``.",
                "",
            ])

        return lines

    def _format_conditional_unit(
        self, conditional_unit: dict[str, Any]
    ) -> list[str]:
        """Format structured conditional-unit metadata as an RST ``:Unit:`` field."""
        selector = conditional_unit["selector"]
        option = selector.removeprefix("model.physics.")
        cases = conditional_unit.get("cases", {})
        lines = [f"   :Unit: Depends on ``{selector}``:", ""]

        for code, case in cases.items():
            label = case["label"]
            kind = case["kind"]
            if kind == "cf":
                raw_unit = case["unit"]
                unit_display = (
                    "``1`` (dimensionless)"
                    if raw_unit == "1"
                    else self._format_unit(raw_unit)
                )
            elif kind == "formula":
                depends = ", ".join(f"``{dep}``" for dep in case["depends_on"])
                bases = ", ".join(self._format_unit(u) for u in case["base_units"])
                unit_display = (
                    f"``{case['expression']}`` "
                    f"(formula; depends on {depends}; base units: {bases})"
                )
            elif kind == "empirical_base":
                basis = self._format_unit(case["basis_unit"])
                log_u = self._format_unit(case["log_unit"])
                unit_display = (
                    f"``{case['expression']}`` "
                    f"(empirical power base for exponent in {basis}; "
                    f"log unit: {log_u})"
                )
            else:
                raise ValueError(f"Unsupported conditional_unit case kind: {kind!r}")

            detail_parts = [f"Equation: ``{case['formula']}``."]
            if note := case.get("note"):
                detail_parts.append(note)
            detail = " ".join(detail_parts)
            choice = (
                f"``{option_text(option, int(code))}``"
                if option in WRITTEN_FORMS
                else f"``{code}`` ({label})"
            )
            lines.append(f"      - {choice}: {unit_display}. {detail}")

        if activation_note := conditional_unit.get("activation_note"):
            lines.extend(["", f"      *Active:* {activation_note}"])
        if inactive_note := conditional_unit.get("inactive_note"):
            lines.extend(["", f"      *Inactive / other values:* {inactive_note}"])
        lines.append("")
        return lines

    def _format_unit_and_legacy_name(self, field_doc: dict[str, Any]) -> list[str]:
        """Format unit and legacy-name metadata for a field."""
        lines = []
        conditional_unit = field_doc.get("conditional_unit")
        unit = field_doc.get("unit")
        if conditional_unit and not field_doc.get("options"):
            lines.extend(self._format_conditional_unit(conditional_unit))
        elif unit and not field_doc.get("options"):
            lines.append(f"   :Unit: {self._format_unit(unit)}")

        legacy_name = field_doc.get("legacy_name")
        if legacy_name:
            lines.append(f"   :Legacy name: ``{legacy_name}``")

        return lines

    def _format_parameter_examples(self, field_doc: dict[str, Any]) -> list[str]:
        """Format literature-backed parameter examples as a compact table."""
        examples = field_doc.get("examples", [])
        if not examples:
            return []

        static_unit = self._format_unit(field_doc.get("unit", ""))
        conditional_unit = field_doc.get("conditional_unit")
        lines = [
            "",
            "   .. rubric:: Example values",
            "",
            "   .. list-table::",
            "      :header-rows: 1",
            "      :widths: 15 40 45",
            "",
            "      * - Value",
            "        - Context",
            "        - Source",
        ]

        for example in examples:
            example_value = example["value"]
            if isinstance(example_value, float):
                example_value = format(example_value, ".7g")
            value = f"``{example_value}``"
            display_unit = static_unit
            if (
                not display_unit
                and conditional_unit
                and (selector := example.get("selector"))
            ):
                case = resolve_conditional_unit_case(
                    conditional_unit, selector.get("value")
                )
                if case is not None and case.kind == "cf" and case.unit is not None:
                    display_unit = (
                        "(dimensionless)"
                        if case.unit == "1"
                        else self._format_unit(case.unit)
                    )
            if display_unit:
                value = f"{value} {display_unit}"

            surfaces = example.get("surfaces", [])
            context_parts = [example["origin"]]
            if surfaces:
                if len(surfaces) == 1:
                    surface_text = surfaces[0]
                else:
                    surface_text = f"{', '.join(surfaces[:-1])} and {surfaces[-1]}"
                context_parts.append(surface_text)
            if example.get("description"):
                context_parts.append(example["description"])
            if example.get("season"):
                context_parts.append(example["season"])
            if selector := example.get("selector"):
                name, choice = selector["name"], selector["value"]
                context_parts.append(
                    f"``{name}: {option_text(name, choice)}``"
                    if name in WRITTEN_FORMS
                    else f"{name}={choice}"
                )
            context = "; ".join(context_parts)

            reference = example["reference"]
            docs_citation_key = reference.get("docs_citation_key")
            if not docs_citation_key:
                raise ValueError(
                    "Example-value sources must be added to the documentation "
                    "bibliography before they are cited"
                )
            source = f":cite:t:`{docs_citation_key}`"
            lines.extend([
                f"      * - {value}",
                f"        - {context}",
                f"        - {source}",
            ])

        return lines

    def _format_field_metadata(
        self, field_doc: dict[str, Any], type_info: dict[str, Any], model_name: str = ""
    ) -> list[str]:
        """Format metadata sections (options, unit, default, constraints).

        Args:
            field_doc: Field documentation dictionary
            type_info: Type information dictionary
            model_name: Name of the containing model (for context)

        Returns
        -------
            List of RST lines for metadata
        """
        lines = []

        # Add options if present
        if field_doc.get("options"):
            # Check if any options are experimental
            has_experimental = any(
                "(experimental)" in opt.get("description", "").lower()
                for opt in field_doc["options"]
            )

            # Add admonition before options if experimental options exist
            if has_experimental:
                lines.append("   .. note::")
                lines.append("")
                lines.append(
                    "      Some options below are marked as **experimental**. "
                    "Users should verify results "
                    "for their specific applications."
                )
                lines.append("")

            lines.append("   :Options:")
            for opt in _written_options(field_doc, model_name):
                opt_str = self._format_option(opt)
                lines.append(f"      | {opt_str}")
            lines.append("")

        lines.extend(self._format_unit_and_legacy_name(field_doc))

        # Add requirement status, then the default value
        lines.extend(self._format_status_and_default(field_doc, model_name))

        # Add default description if available
        default_desc = field_doc.get("default_description")
        if default_desc:
            lines.append(f"   :Default Description: {default_desc}")

        # Add range description if available
        range_desc = field_doc.get("range_description")
        if range_desc:
            lines.append(f"   :Range Description: {range_desc}")

        # Add reference field for RefValue types
        if type_info.get("is_ref_value"):
            lines.append(
                "   :Reference: Optional - provide DOI/citation in standard format"
            )

        # Add constraints
        constraints = field_doc.get("constraints")
        if constraints:
            constraint_str = self._format_constraints(constraints)
            if constraint_str:
                lines.append(f"   :Constraints: {constraint_str}")

        # Add method relationships
        relationships = field_doc.get("relationships")
        if relationships:
            lines.append("")
            lines.append("   .. admonition:: Method Interactions")
            lines.append("      :class: note")
            lines.append("")

            lines.extend(_condition_lines(relationships))

            # Add note if present
            note = relationships.get("note")
            if note:
                lines.append(f"      {note}")
                lines.append("")

            # Add depends_on
            depends = relationships.get("depends_on", [])
            if depends:
                refs = self._format_relationship_targets(depends)
                lines.append(f"      **Depends on:** {refs}")

            # Add provides_to
            provides = relationships.get("provides_to", [])
            if provides:
                refs = self._format_relationship_targets(provides)
                lines.append(f"      **Provides to:** {refs}")

        return lines

    def _format_field(self, field_doc: dict[str, Any], model_name: str) -> list[str]:
        """Format a single field as RST."""
        lines = []
        field_name = field_doc["name"]
        type_info = field_doc.get("type_info", {})

        # Add index entries
        lines.extend(
            self._add_field_index_entries(
                field_name, model_name, field_doc.get("legacy_name")
            )
        )

        # Use input:option directive for YAML configuration options
        lines.append(f".. input:option:: {field_name}")
        aliases = self.PUBLIC_OPTION_ALIASES.get((model_name, field_name))
        if aliases:
            lines.append(f"   :aliases: {', '.join(aliases)}")
        lines.append("")

        # Add description
        lines.extend(self._format_field_description(field_doc))

        # Handle RefValue types - add YAML structure hint
        lines.extend(self._format_ref_value_hint(field_name, field_doc, type_info))

        # Add metadata (options, unit, default, constraints)
        lines.extend(self._format_field_metadata(field_doc, type_info, model_name))

        # Add literature-backed examples independently of defaults
        lines.extend(self._format_parameter_examples(field_doc))

        # Add link to nested model documentation
        nested_model = field_doc.get("nested_model")
        if nested_model:
            lines.append("")
            lines.append(
                self._format_nested_model_link(field_name, nested_model, type_info)
            )

        return lines

    def _format_option(self, option: dict[str, Any]) -> str:
        """Format a single option."""
        value = option["value"]
        name = option["name"]
        desc = option["description"]

        # Apply formatting to description
        desc = self._format_option_description(desc)

        if "written" in option:
            return f"``{option['written']}`` = {desc}"
        return f"``{value}`` ({name}) = {desc}"

    @staticmethod
    def _format_option_description(desc: str) -> str:
        """Format option description with markdown."""
        replacements = [
            ("(recommended)", "**(recommended)**"),
            ("(not recommended)", "**(not recommended)**"),
            ("(experimental)", "**(experimental)**"),
        ]
        for old, new in replacements:
            if old in desc:
                desc = desc.replace(old, new)
        return desc

    def _format_unit(self, unit: str) -> str:
        """Format units for RST display."""
        if not unit:
            return unit

        # Convert to RST substitution format for proper rendering
        unit = unit.replace("³", "^3").replace("²", "^2").replace("⁻", "^-")

        # Handle division
        if "/" in unit:
            parts = unit.split("/")
            if len(parts) == 2:
                numerator = parts[0].strip()
                denominator = parts[1].strip()

                if "^" in denominator:
                    base, exp = denominator.split("^", 1)
                    denominator = f"{base}^-{exp}"
                else:
                    denominator = f"{denominator}^-1"

                numerator = self._process_unit_part(numerator)
                denominator = self._process_unit_part(denominator)

                return f"{numerator} {denominator}"

        return self._process_unit_part(unit)

    @staticmethod
    def _process_unit_part(part: str) -> str:
        """Process a single unit part."""
        known_patterns = [
            "km^-1",
            "mm^-1",
            "m^-1",
            "m^-2",
            "m^-3",
            "m^2",
            "m^3",
            "s^-1",
            "kg^-1",
            "g^-1",
            "K^-1",
            "J^-1",
            "W^-1",
            "h^-1",
            "day^-1",
            "cap^-1",
            "ha^-1",
            "d^-1",
            "d^-2",
        ]

        cf_part = re.sub(r"^([A-Za-z]+)(-?\d+)$", r"\1^\2", part)
        if cf_part in known_patterns:
            return f"|{cf_part}|"

        # Handle compound units. CF exponents ("m-2", "s-1", "m3") become the
        # caret form ("m^-2") that the rst_prolog substitution macros use.
        words = [re.sub(r"^([A-Za-z]+)(-?\d+)$", r"\1^\2", w) for w in part.split()]
        formatted = []
        for word in words:
            if word in known_patterns or (
                "^" in word
                and any(
                    word.startswith(b) for b in ["m", "s", "kg", "K", "W", "h", "d"]
                )
            ):
                formatted.append(f"|{word}|")
            else:
                formatted.append(word)

        return " ".join(formatted)

    @classmethod
    def _format_status_and_default(
        cls, field_doc: dict[str, Any], model_name: str
    ) -> list[str]:
        """Return the Status line, then the Default line where a default exists."""
        lines = []
        status = cls._format_status(field_doc, model_name)
        if status is not None:
            lines.append(f"   :{STATUS_LABEL}: {status}")
        default_label, default_value = cls._format_default(field_doc)
        written = _written_default(field_doc, model_name)
        if written is not None:
            default_value = f"``{written}``"
        if default_label is not None and default_value is not None:
            lines.append(f"   :{default_label}: {default_value}")
        return lines

    @staticmethod
    def _format_status(field_doc: dict[str, Any], model_name: str = "") -> str | None:
        """Return the requirement status of a parameter.

        - Fields declared without a default (Pydantic-required): ``"Required"``
        - Fields the validation layer requires under a recorded condition:
          ``"Required when ..."``, whether or not they carry a default
        - Fields whose omitted value is derived from other inputs at runtime:
          ``"Optional; derived from ..."``
        - Fields the model does not read when omitted: ``"Optional; ..."``
          with the recorded reason
        - Other fields with a default: ``"Optional"``
        - Other fields with ``default=None``: ``STATUS_NO_DEFAULT``
        - Nested models: ``None``, as the structure link describes them, unless
          the validation layer requires them under a recorded condition

        Args:
            field_doc: Field documentation dictionary
            model_name: Name of the model declaring the field, used to look up
                a conditional requirement, derived default or unused-when-omitted
                reason. Omitted for
                callers that have no model context, which simply skips those
                lookups.
        """
        field_name = field_doc.get("name", "")
        condition = required_when(model_name, field_name)
        if field_doc.get("nested_model"):
            return STATUS_REQUIRED_WHEN.format(condition=condition) if condition else None

        default = field_doc.get("default")
        if str(default) == "PydanticUndefined":
            return STATUS_REQUIRED

        if condition:
            return STATUS_REQUIRED_WHEN.format(condition=condition)

        source = derived_default(model_name, field_name)
        reason = unused_when_omitted(model_name, field_name)
        # Both say why an omitted value needs nothing from the user; a runtime
        # derivation takes precedence over "not read".
        omitted_status = (
            STATUS_DERIVED.format(source=source)
            if source
            else STATUS_UNUSED_WHEN_OMITTED.format(reason=reason)
            if reason
            else None
        )
        if omitted_status is not None:
            return omitted_status

        if default is None:
            return STATUS_NO_DEFAULT

        return STATUS_OPTIONAL

    @staticmethod
    def _format_default(field_doc: dict[str, Any]) -> tuple[str, str]:
        """Format default value for display with consistent labeling.

        Returns ("Default", "value") for a field with a real default value, and
        (None, None) otherwise: for required fields, fields without a default
        and nested models. A ``Default`` label therefore always introduces a
        real default value; whether a value must be supplied is stated
        separately by :meth:`_format_status`.

        Site-specific defaults remain defaults. Literature-backed examples are
        rendered separately from the parameter-example catalogue.

        Args:
            field_doc: Field documentation dictionary with is_site_specific flag
        """
        if field_doc.get("nested_model"):
            return None, None

        default = field_doc.get("default")

        if default is None or str(default) == "PydanticUndefined":
            return None, None

        # We have a non-None default value - format it
        if isinstance(default, (str, int, float, bool)):
            if isinstance(default, str):
                display_value = (
                    f"``'{default}'``" if default else "``''`` (empty string)"
                )
            else:
                display_value = f"``{default}``"
        elif isinstance(default, dict) and "value" in default:
            # Enum default with name
            display_value = f"``{default['value']}`` ({default.get('name', '')})"
        elif isinstance(default, list):
            # Format lists more readably
            if len(default) <= 5:
                display_value = f"``{default!r}``"
            else:
                # Truncate long lists
                display_value = (
                    f"``[{default[0]!r}, {default[1]!r}, ..., {default[-1]!r}]``"
                )
        else:
            # For complex defaults, try to represent them nicely
            try:
                display_value = f"``{json.dumps(default)}``"
            except (TypeError, ValueError):
                display_value = f"``{default}``"

        return "Default", display_value

    @staticmethod
    def _format_constraints(constraints: dict[str, Any]) -> str:
        """Format constraints for display."""
        parts = []

        # Numeric constraints
        constraint_map = {
            "gt": ">",
            "ge": ">=",
            "lt": "<",
            "le": "<=",
            "multiple_of": "Must be a multiple of",
            "min_length": "Minimum length",
            "max_length": "Maximum length",
            "pattern": "Must match regex pattern",
        }

        numeric_bounds = {"gt", "ge", "lt", "le"}
        for key, desc in constraint_map.items():
            if key in constraints:
                value = constraints[key]
                separator = " " if key in numeric_bounds else ": "
                parts.append(f"{desc}{separator}``{value!r}``")

        # Allowed values
        if "allowed_values" in constraints:
            values = constraints["allowed_values"]
            values_str = ", ".join(f"``{v!r}``" for v in values)
            parts.append(f"Allowed values: {values_str}")

        return "; ".join(parts)

    @staticmethod
    def _get_initial_state_message(
        field_name: str, nested_model: str, nested_lower: str
    ) -> str:
        """Get message for initial state models."""
        basic_states = {
            "InitialStatePaved",
            "InitialStateBldgs",
            "InitialStateBsoil",
            "InitialStateWater",
        }

        if nested_model in basic_states:
            return (
                f"   For ``{field_name}``, one generic SurfaceInitialState object "
                f"is used to specify initial conditions - "
                f"see :doc:`surfaceinitialstate` for details."
            )
        return (
            f"   For ``{field_name}``, one vegetation-specific initial state "
            f"with additional parameters is used - "
            f"see :doc:`{nested_lower}` for details."
        )

    @staticmethod
    def _format_nested_model_link(
        field_name: str, nested_model: str, type_info: dict[str, Any]
    ) -> str:
        """Format link to nested model documentation."""
        nested_lower = nested_model.lower()

        # Build message based on type
        message = ""

        # Check type and build appropriate message
        if type_info.get("is_ref_value"):
            message = (
                f"   The structure for the ``value`` key of ``{field_name}`` "
                f"is detailed in :doc:`{nested_lower}`."
            )
        elif type_info.get("is_list"):
            if nested_model == "SurfaceInitialState":
                message = (
                    f"   For ``{field_name}``, a list of generic SurfaceInitialState "
                    f"objects is used to specify initial conditions for each layer - "
                    f"see :doc:`surfaceinitialstate` for details."
                )
            else:
                message = (
                    f"   Each item in the ``{field_name}`` list must conform to the "
                    f":doc:`{nested_lower}` structure."
                )
        elif type_info.get("is_dict"):
            message = (
                f"   Each value in the ``{field_name}`` mapping must conform to the "
                f":doc:`{nested_lower}` structure."
            )
        elif (
            nested_model.startswith("InitialState") and nested_model != "InitialStates"
        ):
            message = RSTGenerator._get_initial_state_message(
                field_name, nested_model, nested_lower
            )
        else:
            message = (
                f"   The ``{field_name}`` parameter group is defined by the "
                f":doc:`{nested_lower}` structure."
            )

        return message

    def _generate_index_dropdown(self) -> str:
        """Generate index.rst with collapsible dropdown sections (mixed approach)."""
        lines = [
            ".. _yaml_config_reference:",
            "",
            "YAML Configuration Reference",
            "============================",
            "",
            "This documentation follows the hierarchical structure of SUEWS YAML configuration files.",
            "",
            ".. note::",
            "   Parameter groups with many fields are shown in collapsible dropdowns.",
            "   Click on the dropdown to expand and see the parameters.",
            "",
        ]

        # Build the hierarchical structure from the models
        hierarchy = self._build_hierarchy()

        # Choose display style (uncomment the one you want):
        # Style 1: Simple nested list (all fields visible)
        # self._generate_hierarchy_rst_simple(hierarchy, lines, level=0, max_level=5)

        # Style 2: Mixed approach with collapsible sections for long groups (recommended)
        self._generate_hierarchy_rst_collapsible(hierarchy, lines, level=0, max_level=5)

        # Style 3: Aggressive collapse (most compact, everything >5 fields collapsed)
        # self._generate_hierarchy_rst_aggressive_collapse(hierarchy, lines, level=0, max_level=5)

        # Add toctree at the end with all documents (hidden)
        lines.extend([
            "",
            ".. toctree::",
            "   :hidden:",
            "   :maxdepth: 3",
            "",
        ])

        # Add all model files to toctree (excluding RefValue and Reference)
        for model_name in sorted(self.models.keys()):
            if model_name not in {"RefValue", "Reference"}:
                lines.append(f"   {model_name.lower()}")

        return "\n".join(lines)

    def _generate_index_simple(self) -> str:
        """Generate index.rst with simple nested list (all fields visible)."""
        lines = [
            ".. _yaml_config_reference:",
            "",
            "YAML Configuration Reference (Simple Layout)",
            "=============================================",
            "",
            "This documentation follows the hierarchical structure of SUEWS YAML configuration files.",
            "",
        ]

        # Build the hierarchical structure from the models
        hierarchy = self._build_hierarchy()

        # Simple nested list style
        self._generate_hierarchy_rst_simple(hierarchy, lines, level=0, max_level=5)

        # Add toctree at the end with all documents (hidden)
        lines.extend([
            "",
            ".. toctree::",
            "   :hidden:",
            "   :maxdepth: 3",
            "",
        ])

        # Add all model files to toctree (excluding RefValue and Reference)
        for model_name in sorted(self.models.keys()):
            if model_name not in {"RefValue", "Reference"}:
                lines.append(f"   {model_name.lower()}")

        return "\n".join(lines)

    def _generate_index_compact(self) -> str:
        """Generate index.rst with aggressive collapsing (most compact)."""
        lines = [
            ".. _yaml_config_reference:",
            "",
            "YAML Configuration Reference (Compact Layout)",
            "==============================================",
            "",
            "This documentation follows the hierarchical structure of SUEWS YAML configuration files.",
            "",
        ]

        # Build the hierarchical structure from the models
        hierarchy = self._build_hierarchy()

        # Aggressive collapse style
        self._generate_hierarchy_rst_compact(hierarchy, lines, level=0, max_level=5)

        # Add toctree at the end with all documents (hidden)
        lines.extend([
            "",
            ".. toctree::",
            "   :hidden:",
            "   :maxdepth: 3",
            "",
        ])

        # Add all model files to toctree (excluding RefValue and Reference)
        for model_name in sorted(self.models.keys()):
            if model_name not in {"RefValue", "Reference"}:
                lines.append(f"   {model_name.lower()}")

        return "\n".join(lines)

    def _generate_preview_index(self) -> str:
        """Generate preview navigation page with links to all style demos."""
        lines = [
            ".. _yaml_config_reference_preview:",
            "",
            "YAML Configuration Reference - Style Preview",
            "=============================================",
            "",
            "This preview page allows you to compare different documentation styles for the YAML configuration reference.",
            "",
            "Choose a style to preview:",
            "",
            ".. grid:: 3",
            "   :gutter: 3",
            "",
            "   .. grid-item-card:: Simple Layout",
            "      :link: index-simple",
            "      :link-type: doc",
            "",
            "      All configuration fields visible in a nested list format.",
            "      Best for quick scanning and searching.",
            "",
            "   .. grid-item-card:: Dropdown Layout",
            "      :link: index-dropdown",
            "      :link-type: doc",
            "",
            "      Mixed approach with dropdown sections for long parameter groups.",
            "      Balances readability and compactness with interactive dropdowns.",
            "",
            "   .. grid-item-card:: Compact Layout",
            "      :link: index-compact",
            "      :link-type: doc",
            "",
            "      Aggressive collapsing for maximum compactness.",
            "      Everything with >5 fields is collapsed.",
            "",
            "   .. grid-item-card:: Tabbed Layout",
            "      :link: index-tabbed",
            "      :link-type: doc",
            "",
            "      Interactive tabbed interface for navigation.",
            "      Modern UI but requires JavaScript.",
            "",
            "   .. grid-item-card:: Hybrid Layout",
            "      :link: index-hybrid",
            "      :link-type: doc",
            "",
            "      **Recommended** - Tabs for major sections, dropdowns for details.",
            "      Best of both worlds: intuitive navigation with compact display.",
            "",
            ".. note::",
            "   This is a preview mode. In production, only one style will be used.",
            "",
            ".. toctree::",
            "   :hidden:",
            "   :maxdepth: 1",
            "",
            "   index-simple",
            "   index-dropdown",
            "   index-compact",
            "   index-tabbed",
            "   index-hybrid",
            "",
        ]

        # Add all model files to hidden toctree
        for model_name in sorted(self.models.keys()):
            if model_name not in {"RefValue", "Reference"}:
                lines.append(f"   {model_name.lower()}")

        return "\n".join(lines)

    def _generate_index_tabs(self) -> str:
        """Generate index-tabs.rst with tabbed layout."""
        lines = [
            ".. _yaml_config_reference_tabs:",
            "",
            "YAML Configuration Reference (Tabbed Layout)",
            "=============================================",
            "",
            "This documentation follows the hierarchical structure of SUEWS YAML configuration files.",
            "",
            ".. note::",
            "   Click on the tabs below to navigate through different configuration sections.",
            "",
        ]

        # Build the hierarchical structure from the models
        hierarchy = self._build_hierarchy()

        # Use the tabbed layout style
        self._generate_hierarchy_rst_tabbed(hierarchy, lines, level=0, max_level=6)

        # Add toctree at the end with all documents (hidden)
        lines.extend([
            "",
            ".. toctree::",
            "   :hidden:",
            "   :maxdepth: 3",
            "",
        ])

        # Add all model files to toctree (excluding RefValue and Reference)
        for model_name in sorted(self.models.keys()):
            if model_name not in {"RefValue", "Reference"}:
                lines.append(f"   {model_name.lower()}")

        return "\n".join(lines)

    def _generate_index_hybrid(self) -> str:
        """Generate index.rst with hybrid layout (tabs at top levels, dropdowns for deeper levels)."""
        lines = [
            ".. _yaml_config_reference:",
            "",
            "YAML Configuration Reference",
            "============================",
            "",
            "This documentation follows the hierarchical structure of SUEWS YAML configuration files.",
            "",
            ".. note::",
            "   Navigate through configuration sections using the tabs below. ",
            "   Click on dropdowns to expand and see detailed parameters.",
            "",
        ]

        # Build the hierarchical structure from the models
        hierarchy = self._build_hierarchy()

        # Use the hybrid layout style - tabs for top 2 levels, dropdowns for rest
        self._generate_hierarchy_rst_hybrid(
            hierarchy, lines, level=0, tab_levels=3, max_level=6
        )

        # Add toctree at the end with all documents (hidden)
        lines.extend([
            "",
            ".. toctree::",
            "   :hidden:",
            "   :maxdepth: 3",
            "",
        ])

        # Add all model files to toctree (excluding RefValue and Reference)
        for model_name in sorted(self.models.keys()):
            if model_name not in {"RefValue", "Reference"}:
                lines.append(f"   {model_name.lower()}")

        return "\n".join(lines)

    def _build_hierarchy(self) -> dict:
        """Build hierarchical structure from model relationships."""
        hierarchy = {}

        # Start with SUEWSConfig as root
        if "SUEWSConfig" in self.models:
            # Get full model structure including simple fields
            hierarchy["SUEWSConfig"] = self._get_model_children("SUEWSConfig", depth=0)

        return hierarchy

    def _get_model_children(self, model_name: str, depth: int = 0) -> dict:
        """Get children of a model based on its fields."""
        if model_name not in self.models:
            return {"title": model_name, "children": {}, "simple_fields": []}

        model_data = self.models[model_name]
        result = {
            "title": model_data.get("title", model_name),
            "model": model_name,
            "children": {},
            "simple_fields": [],  # Add simple fields list
        }

        # Stop expanding at certain depth or for profile/utility types
        profile_types = {"DayProfile", "HourlyProfile", "WeeklyProfile"}
        utility_types = {"Reference", "RefValue"}

        # Don't expand profile types or utility types or if we're too deep
        if model_name in profile_types or model_name in utility_types or depth > 4:
            return result

        # Collect all fields - both nested models and simple fields
        for field in model_data.get("fields", []):
            field_name = field["name"]
            nested_model = field.get("nested_model")

            # Skip Reference and RefValue as they're utility types
            if (
                nested_model
                and nested_model in self.models
                and nested_model not in utility_types
            ):
                # For profile types, just note the field name without expanding
                if nested_model in profile_types:
                    # Add profile fields as simple fields instead
                    result["simple_fields"].append({
                        "name": field_name,
                        "type": nested_model,
                        "description": field.get("description", ""),
                    })
                else:
                    # Use field name as key, get nested model structure
                    field_key = field_name
                    # For certain models with generic names, use field-specific titles
                    child_info = self._get_model_children(nested_model, depth + 1)

                    # Special handling for InitialStates fields of the layers
                    if model_name == "InitialStates" and field_key in {
                        "roofs",
                        "walls",
                    }:
                        # These are lists of layer states, show with proper field name
                        child_info["title"] = f"{field_key.capitalize()} Initial State"

                    # Only add if we don't already have this exact field
                    # (This allows multiple fields with the same nested model but different names)
                    if field_key not in result["children"]:
                        result["children"][field_key] = child_info
            elif not field_name.startswith("_"):
                result["simple_fields"].append({
                    "name": field_name,
                    "type": field.get("type", ""),
                    "description": field.get("description", ""),
                })

        return result

    def _generate_hierarchy_rst(self, hierarchy: dict, lines: list, level: int = 0):
        """Generate RST from hierarchy with proper heading levels."""
        # RST heading characters for different levels
        heading_chars = ["=", "-", "~", "^", '"', "'"]

        for model_name, model_info in hierarchy.items():
            title = model_info.get("title", model_name)
            model_ref = model_info.get("model", model_name)
            children = model_info.get("children", {})

            # Add heading
            if level < len(heading_chars):
                lines.append("")
                lines.append(title)
                lines.append(heading_chars[level] * len(title))

                # Add link to detail page
                lines.append(f":doc:`{model_ref.lower()}`")

                # Process children
                if children:
                    self._generate_hierarchy_rst(children, lines, level + 1)

    def _generate_hierarchy_rst_simple(
        self, hierarchy: dict, lines: list, level: int = 0, max_level: int = 4
    ):
        """Generate RST as a simple nested list, showing all fields sequentially."""
        # In RST, nested lists use indentation, not different markers
        # We'll use * for odd levels and - for even levels
        list_markers = ["*", "-", "*", "-"]

        for model_name, model_info in hierarchy.items():
            title = model_info.get("title", model_name)
            model_ref = model_info.get("model", model_name)
            children = model_info.get("children", {})
            simple_fields = model_info.get("simple_fields", [])

            # Skip if we're beyond max level
            if level >= max_level:
                return

            # Indent for nested lists
            indent = "  " * level
            marker = list_markers[min(level, len(list_markers) - 1)]

            # Create the main entry based on level
            if level == 0:
                # Top level - just the document link
                lines.append(f"{indent}{marker} :doc:`{title} <{model_ref.lower()}>`")
                lines.append("")
            else:
                # For nested items, use doc link
                lines.append(f"{indent}{marker} :doc:`{title} <{model_ref.lower()}>`")
                lines.append("")

            # Process children - both simple fields and nested models at the next level
            if level + 1 < max_level:
                next_indent = "  " * (level + 1)
                next_marker = list_markers[min(level + 1, len(list_markers) - 1)]

                # First list simple fields
                if simple_fields:
                    for field in simple_fields:
                        field_name = field["name"]
                        # Skip ref fields
                        if field_name == "ref":
                            continue
                        # Use :option: with model prefix for field references
                        option_ref = f"{model_ref}__{field_name}"
                        lines.append(
                            f"{next_indent}{next_marker} :option:`{option_ref}`"
                        )
                        lines.append("")

                    # Add extra blank line after simple fields if there are nested children
                    if children:
                        lines.append("")

                # Then recursively process nested items
                if children:
                    # Recursively call for each child
                    self._generate_hierarchy_rst_simple(
                        children, lines, level + 1, max_level
                    )

    @staticmethod
    def _format_collapsible_fields(fields: list, indent: str) -> list[str]:
        """Format fields as a collapsible section using dropdown.

        Args:
            fields: List of field dictionaries
            indent: Base indentation

        Returns
        -------
            List of RST lines
        """
        lines = []
        field_count = len([f for f in fields if f["name"] != "ref"])

        lines.append(f"{indent}.. dropdown:: {field_count} parameters")
        lines.append(f"{indent}   :class-container: sd-shadow-sm")
        lines.append(f"{indent}   :chevron: down-up")
        lines.append("")

        # Add fields inside dropdown
        dropdown_indent = indent + "   "
        for field in fields:
            field_name = field["name"]
            if field_name == "ref":
                continue
            lines.append(f"{dropdown_indent}- :input:option:`{field_name}`")
        lines.append("")

        return lines

    def _format_fields_by_count(
        self,
        fields: list,
        indent: str,
        field_count: int,
        collapse_threshold: int = 15,
        horizontal_threshold: int = 8,
    ) -> list[str]:
        """Format fields based on their count using appropriate display style.

        Args:
            fields: List of field dictionaries
            indent: Base indentation
            field_count: Pre-calculated field count
            collapse_threshold: Threshold for using collapsible sections
            horizontal_threshold: Threshold for using horizontal lists

        Returns
        -------
            List of RST lines
        """
        lines = []

        if field_count > collapse_threshold:
            # Use collapsible section for many fields
            lines.extend(self._format_collapsible_fields(fields, indent))
        elif field_count > horizontal_threshold:
            # Use columns for medium number of fields
            columns = 3
            field_lines = self._format_field_list(fields, indent, columns)
            lines.extend(field_lines)
            lines.append("")
        else:
            # Normal list for few fields
            field_lines = self._format_field_list(fields, indent, 0)
            lines.extend(field_lines)
            lines.append("")

        return lines

    def _generate_hierarchy_rst_collapsible(
        self, hierarchy: dict, lines: list, level: int = 0, max_level: int = 4
    ):
        """Generate RST with collapsible sections for long parameter groups."""
        # In RST, nested lists use indentation
        list_markers = ["*", "-", "*", "-"]

        # Thresholds for different display styles
        COLLAPSE_THRESHOLD = 15
        HORIZONTAL_THRESHOLD = 8

        for model_name, model_info in hierarchy.items():
            title = model_info.get("title", model_name)
            model_ref = model_info.get("model", model_name)
            children = model_info.get("children", {})
            simple_fields = model_info.get("simple_fields", [])

            # Skip if we're beyond max level
            if level >= max_level:
                return

            # Count non-ref fields
            field_count = len([f for f in simple_fields if f["name"] != "ref"])

            # Indent for nested lists
            indent = "  " * level
            marker = list_markers[min(level, len(list_markers) - 1)]

            # Create the main entry
            lines.append(f"{indent}{marker} :doc:`{title} <{model_ref.lower()}>`")
            lines.append("")

            # Process children - both simple fields and nested models
            if level + 1 < max_level:
                next_indent = "  " * (level + 1)

                # Handle simple fields based on count
                if field_count > 0:
                    field_lines = self._format_fields_by_count(
                        simple_fields,
                        next_indent,
                        field_count,
                        COLLAPSE_THRESHOLD,
                        HORIZONTAL_THRESHOLD,
                    )
                    lines.extend(field_lines)

                # Recursively process nested items
                if children:
                    self._generate_hierarchy_rst_collapsible(
                        children, lines, level + 1, max_level
                    )

    @staticmethod
    def _format_dropdown_fields(fields: list, indent: str) -> list[str]:
        """Format fields as a dropdown section.

        Args:
            fields: List of field dictionaries
            indent: Base indentation

        Returns
        -------
            List of RST lines
        """
        lines = []
        field_count = len([f for f in fields if f["name"] != "ref"])

        lines.append(f"{indent}.. dropdown:: {field_count} parameters")
        lines.append(f"{indent}   :class-container: sd-shadow-sm")
        lines.append("")

        # Add fields inside dropdown
        dropdown_indent = indent + "   "
        for field in fields:
            field_name = field["name"]
            if field_name == "ref":
                continue
            lines.append(f"{dropdown_indent}- :input:option:`{field_name}`")
        lines.append("")

        return lines

    def _generate_hierarchy_rst_compact(
        self, hierarchy: dict, lines: list, level: int = 0, max_level: int = 4
    ):
        """Generate RST with aggressive collapsing - most sections collapsed by default."""
        # In RST, nested lists use indentation
        list_markers = ["*", "-", "*", "-"]

        # More aggressive thresholds - collapse almost everything
        COLLAPSE_THRESHOLD = 5
        HORIZONTAL_THRESHOLD = 20

        for model_name, model_info in hierarchy.items():
            title = model_info.get("title", model_name)
            model_ref = model_info.get("model", model_name)
            children = model_info.get("children", {})
            simple_fields = model_info.get("simple_fields", [])

            # Skip if we're beyond max level
            if level >= max_level:
                return

            # Count non-ref fields
            field_count = len([f for f in simple_fields if f["name"] != "ref"])

            # Indent for nested lists
            indent = "  " * level
            marker = list_markers[min(level, len(list_markers) - 1)]

            # Create the main entry
            lines.append(f"{indent}{marker} :doc:`{title} <{model_ref.lower()}>`")
            lines.append("")

            # Process children - both simple fields and nested models
            if level + 1 < max_level:
                next_indent = "  " * (level + 1)

                # Handle simple fields based on count
                if field_count > 0:
                    if field_count > COLLAPSE_THRESHOLD:
                        # Use dropdown for many fields
                        lines.extend(
                            self._format_dropdown_fields(simple_fields, next_indent)
                        )
                    elif field_count > HORIZONTAL_THRESHOLD:
                        # Use columns for medium number of fields
                        columns = 3
                        field_lines = self._format_field_list(
                            simple_fields, next_indent, columns
                        )
                        lines.extend(field_lines)
                        lines.append("")
                    else:
                        # Normal list for few fields
                        field_lines = self._format_field_list(
                            simple_fields, next_indent, 0
                        )
                        lines.extend(field_lines)
                        lines.append("")

                # Recursively process nested items
                if children:
                    self._generate_hierarchy_rst_collapsible(
                        children, lines, level + 1, max_level
                    )

    @staticmethod
    def _format_field_list(fields: list, indent: str, columns: int = 0) -> list[str]:
        """Format a list of fields as RST with optional columns.

        Args:
            fields: List of field dictionaries
            indent: Indentation string
            columns: Number of columns (0 for simple list, 2-3 for hlist)

        Returns
        -------
            List of formatted RST lines
        """
        lines = []
        # Filter out ref fields
        filtered_fields = [f for f in fields if f.get("name") != "ref"]

        if columns > 0:
            lines.append(f"{indent}.. hlist::")
            lines.append(f"{indent}   :columns: {columns}")
            lines.append("")
            for field in filtered_fields:
                field_name = (
                    field.get("name", field) if isinstance(field, dict) else field
                )
                lines.append(f"{indent}   * :input:option:`{field_name}`")
        else:
            for field in filtered_fields:
                field_name = (
                    field.get("name", field) if isinstance(field, dict) else field
                )
                lines.append(f"{indent}* :input:option:`{field_name}`")

        return lines

    @staticmethod
    def _get_field_display_format(field_count: int) -> int:
        """Determine the display format based on field count.

        Args:
            field_count: Number of fields to display

        Returns
        -------
            Number of columns (0 for list, 2-3 for columns)
        """
        if field_count > 15:
            return 3
        elif field_count > 8:
            return 2
        else:
            return 0

    def _generate_parameters_tab_content(
        self, fields: list, indent: str, field_count: int
    ) -> list[str]:
        """Generate content for a Parameters tab.

        Args:
            fields: List of simple fields
            indent: Base indentation
            field_count: Pre-calculated field count

        Returns
        -------
            List of RST lines for the tab content
        """
        lines = []
        columns = self._get_field_display_format(field_count)

        if columns > 0:
            lines.append(f"{indent}      .. hlist::")
            lines.append(f"{indent}         :columns: {columns}")
            lines.append("")
            for field in fields:
                field_name = field["name"]
                if field_name == "ref":
                    continue
                lines.append(f"{indent}         * :input:option:`{field_name}`")
        else:
            for field in fields:
                field_name = field["name"]
                if field_name == "ref":
                    continue
                lines.append(f"{indent}      * :input:option:`{field_name}`")

        lines.append("")
        return lines

    def _generate_nested_model_tab_content(
        self, tab_name: str, tab_content: dict, indent: str, level: int, max_level: int
    ) -> list[str]:
        """Generate content for a nested model tab.

        Args:
            tab_name: Name of the tab
            tab_content: Content dictionary for the tab
            indent: Base indentation
            level: Current nesting level
            max_level: Maximum nesting level

        Returns
        -------
            List of RST lines for the tab content
        """
        lines = []
        child_model = tab_content.get("model", tab_name)
        child_children = tab_content.get("children", {})
        child_simple_fields = tab_content.get("simple_fields", [])

        # Count non-ref fields in this child
        child_field_count = len([f for f in child_simple_fields if f["name"] != "ref"])

        # If this tab only has simple fields (no nested children), expand them directly
        if child_field_count > 0 and not child_children:
            lines.append(f"{indent}      :doc:`{tab_name} <{child_model.lower()}>`")
            lines.append("")
            lines.append(f"{indent}      **Parameters:**")
            lines.append("")

            # Generate field list
            columns = self._get_field_display_format(child_field_count)
            field_lines = self._format_field_list(
                child_simple_fields, f"{indent}      ", columns
            )
            lines.extend(field_lines)
            lines.append("")
        else:
            # Has nested children or no fields - keep original behavior
            lines.append(f"{indent}      :doc:`{tab_name} <{child_model.lower()}>`")
            lines.append("")

            # Then recurse for nested content if needed
            if child_children:
                nested_lines = []
                self._generate_hierarchy_rst_tabbed(
                    {tab_name: tab_content},
                    nested_lines,
                    0,  # Reset level for clean nesting inside tab
                    max_level - level - 1,
                )
                # Add the nested content with proper indentation
                for i, nested_line in enumerate(nested_lines):
                    if i == 0 and nested_line.startswith("**"):
                        continue  # Skip duplicate title
                    if nested_line:
                        lines.append(f"{indent}      {nested_line}")
                    else:
                        lines.append("")

        return lines

    def _generate_hierarchy_rst_tabbed(
        self, hierarchy: dict, lines: list, level: int = 0, max_level: int = 4
    ):
        """Generate RST with nested tabs for parameter groups."""
        # Process each model in the hierarchy
        for model_name, model_info in hierarchy.items():
            title = model_info.get("title", model_name)
            model_ref = model_info.get("model", model_name)
            children = model_info.get("children", {})
            simple_fields = model_info.get("simple_fields", [])

            # Skip if we're beyond max level
            if level >= max_level:
                return

            # Count non-ref fields
            field_count = len([f for f in simple_fields if f["name"] != "ref"])

            # Indent for nested content
            indent = "  " * level

            # Create the main entry with link
            # Don't add the main doc link at level 0 since it will be in tabs
            if level > 0:
                lines.append(
                    f"{indent}**{title}** - :doc:`Go to xx documentation <{model_ref.lower()}>`"
                )
                lines.append("")

            # If we have both simple fields and children, use tabs
            if (field_count > 0 or children) and level + 1 < max_level:
                # Determine if we need tabs
                tabs_needed = []
                if field_count > 0:
                    tabs_needed.append(("Parameters", simple_fields))
                for child_name, child_info in children.items():
                    child_title = child_info.get("title", child_name)
                    tabs_needed.append((child_title, child_info))

                # If we have multiple groups, use tabs
                if len(tabs_needed) > 1:
                    lines.append(f"{indent}.. tab-set::")
                    lines.append("")

                    for tab_name, tab_content in tabs_needed:
                        # Clean up tab name for use as a label
                        tab_label = tab_name.replace(" ", "_").replace("/", "_")

                        lines.append(f"{indent}   .. tab-item:: {tab_name}")
                        if tab_label != tab_name:
                            lines.append(f"{indent}      :name: {tab_label}")
                        lines.append("")

                        if tab_name == "Parameters":
                            # Generate parameters tab content
                            param_lines = self._generate_parameters_tab_content(
                                tab_content, indent, field_count
                            )
                            lines.extend(param_lines)
                        else:
                            # Generate nested model tab content
                            nested_lines = self._generate_nested_model_tab_content(
                                tab_name, tab_content, indent, level, max_level
                            )
                            lines.extend(nested_lines)

                elif field_count > 0:
                    # Only simple fields, no tabs needed
                    lines.append(f"{indent}**Parameters:**")
                    lines.append("")

                    columns = self._get_field_display_format(field_count)
                    field_lines = self._format_field_list(
                        simple_fields, indent, columns
                    )
                    lines.extend(field_lines)
                    lines.append("")

                elif children:
                    # Only children, recurse without tabs
                    self._generate_hierarchy_rst_tabbed(
                        children, lines, level + 1, max_level
                    )

    def _generate_hierarchy_rst_hybrid(
        self,
        hierarchy: dict,
        lines: list,
        level: int = 0,
        tab_levels: int = 2,
        max_level: int = 5,
    ):
        """Generate RST with hybrid layout - tabs for top levels, dropdowns for deeper levels.

        Args:
            hierarchy: The hierarchy structure to render
            lines: List to append RST lines to
            level: Current nesting level
            tab_levels: Number of levels to use tabs for (default 2)
            max_level: Maximum nesting level
        """
        # Use a modified tabbed generation that switches to dropdowns after tab_levels
        self._generate_hierarchy_rst_tabbed_hybrid(
            hierarchy, lines, level, tab_levels, max_level
        )

    @staticmethod
    def _format_option_ref(field_name: str, model_name: str | None = None) -> str:
        """Format an :input:option: cross-reference qualified by owning model."""
        if model_name and model_name not in {"RefValue", "Reference"}:
            return f":input:option:`{field_name} <{model_name.lower()}.{field_name}>`"
        return f":input:option:`{field_name}`"

    def _generate_hierarchy_rst_tabbed_hybrid(  # noqa: PLR0912, PLR0914, PLR0915
        self,
        hierarchy: dict,
        lines: list,
        level: int = 0,
        tab_levels: int = 2,
        max_level: int = 5,
    ):
        """Generate RST with tabs up to tab_levels, then switch to dropdowns."""
        # Check if we should use tabs or dropdowns
        if level >= tab_levels:
            # Switch to dropdown style for deeper levels
            self._generate_hierarchy_rst_with_dropdowns(
                hierarchy, lines, level, max_level
            )
            return

        # Otherwise continue with tabbed style
        for _, model_info in hierarchy.items():  # noqa: PLR1702
            children = model_info.get("children", {})
            simple_fields = model_info.get("simple_fields", [])
            parent_model = model_info.get("model")

            if level >= max_level:
                return

            field_count = len([f for f in simple_fields if f["name"] != "ref"])
            indent = "  " * level

            # Create tabs if we have content
            if (field_count > 0 or children) and level + 1 < max_level:
                tabs_needed = []
                if field_count > 0:
                    tabs_needed.append(("Parameters", simple_fields))
                for child_name, child_info in children.items():
                    child_title = child_info.get("title", child_name)
                    tabs_needed.append((child_title, child_info))

                if len(tabs_needed) > 1:
                    lines.append(f"{indent}.. tab-set::")
                    lines.append("")

                    for tab_name, tab_content in tabs_needed:
                        tab_label = tab_name.replace(" ", "_").replace("/", "_")

                        lines.append(f"{indent}   .. tab-item:: {tab_name}")
                        if tab_label != tab_name:
                            lines.append(f"{indent}      :name: {tab_label}")
                        lines.append("")

                        if tab_name == "Parameters":
                            # Show parameter list - use parent model_ref for these
                            columns = self._get_field_display_format(field_count)
                            if columns > 0:
                                lines.append(f"{indent}      .. hlist::")
                                lines.append(f"{indent}         :columns: {columns}")
                                lines.append("")
                                for field in tab_content:
                                    if field["name"] != "ref":
                                        ref = self._format_option_ref(
                                            field["name"], parent_model
                                        )
                                        lines.append(f"{indent}         * {ref}")
                            else:
                                for field in tab_content:
                                    if field["name"] != "ref":
                                        ref = self._format_option_ref(
                                            field["name"], parent_model
                                        )
                                        lines.append(f"{indent}      * {ref}")
                            lines.append("")
                        else:
                            # Nested model tab
                            child_model = tab_content.get("model", tab_name)
                            lines.append(
                                f"{indent}      :doc:`{tab_name} <{child_model.lower()}>`"
                            )
                            lines.append("")

                            # Recurse with hybrid logic - need to ensure proper indentation
                            if level + 1 < tab_levels:
                                # Still in tab territory - add content with proper tab indentation
                                temp_lines = []
                                self._generate_hierarchy_rst_tabbed_hybrid(
                                    {tab_name: tab_content},
                                    temp_lines,
                                    level + 1,
                                    tab_levels,
                                    max_level,
                                )
                                # Add the generated lines with proper indentation for tab content
                                for line in temp_lines:
                                    if line:  # Non-empty lines
                                        lines.append(f"{indent}      {line}")
                                    else:  # Preserve empty lines
                                        lines.append("")
                            else:
                                # Switch to dropdowns for deeper content
                                child_children = tab_content.get("children", {})
                                child_fields = tab_content.get("simple_fields", [])

                                if child_children or child_fields:
                                    # Generate dropdown-style content inline
                                    next_level_indent = (
                                        "      "  # Tab content indentation
                                    )

                                    # Handle simple fields with dropdowns
                                    field_count_child = len([
                                        f
                                        for f in child_fields
                                        if f.get("name") != "ref"
                                    ])
                                    if field_count_child > 0:
                                        if field_count_child > 8:
                                            lines.append(
                                                f"{indent}{next_level_indent}.. dropdown:: {field_count_child} parameters"
                                            )
                                            lines.append(
                                                f"{indent}{next_level_indent}   :class-container: sd-shadow-sm"
                                            )
                                            lines.append(
                                                f"{indent}{next_level_indent}   :chevron: down-up"
                                            )
                                            lines.append("")
                                            for field in child_fields:
                                                if field.get("name") != "ref":
                                                    ref = self._format_option_ref(
                                                        field["name"], child_model
                                                    )
                                                    lines.append(
                                                        f"{indent}{next_level_indent}   - {ref}"
                                                    )
                                        else:
                                            for field in child_fields:
                                                if field.get("name") != "ref":
                                                    ref = self._format_option_ref(
                                                        field["name"], child_model
                                                    )
                                                    lines.append(
                                                        f"{indent}{next_level_indent}* {ref}"
                                                    )
                                        lines.append("")

                                    # Handle nested children
                                    for (
                                        nested_name,
                                        nested_info,
                                    ) in child_children.items():
                                        nested_title = nested_info.get(
                                            "title", nested_name
                                        )
                                        nested_model = nested_info.get(
                                            "model", nested_name
                                        )
                                        lines.append(
                                            f"{indent}{next_level_indent}* :doc:`{nested_title} <{nested_model.lower()}>`"
                                        )
                                        lines.append("")

                                        # Add their fields as dropdowns if they have many
                                        nested_fields = nested_info.get(
                                            "simple_fields", []
                                        )
                                        nested_field_count = len([
                                            f
                                            for f in nested_fields
                                            if f.get("name") != "ref"
                                        ])
                                        if nested_field_count > 8:
                                            lines.append(
                                                f"{indent}{next_level_indent}  .. dropdown:: {nested_field_count} parameters"
                                            )
                                            lines.append(
                                                f"{indent}{next_level_indent}     :class-container: sd-shadow-sm"
                                            )
                                            lines.append(
                                                f"{indent}{next_level_indent}     :chevron: down-up"
                                            )
                                            lines.append("")
                                            for field in nested_fields:
                                                if field.get("name") != "ref":
                                                    ref = self._format_option_ref(
                                                        field["name"], nested_model
                                                    )
                                                    lines.append(
                                                        f"{indent}{next_level_indent}     - {ref}"
                                                    )
                                            lines.append("")
                                        elif nested_field_count > 0:
                                            for field in nested_fields:
                                                if field.get("name") != "ref":
                                                    ref = self._format_option_ref(
                                                        field["name"], nested_model
                                                    )
                                                    lines.append(
                                                        f"{indent}{next_level_indent}  - {ref}"
                                                    )
                                            lines.append("")

                elif field_count > 0:
                    # Only simple fields, no tabs needed
                    lines.append(f"{indent}**Parameters:**")
                    lines.append("")
                    columns = self._get_field_display_format(field_count)
                    field_lines = self._format_field_list(
                        simple_fields, indent, columns
                    )
                    lines.extend(field_lines)
                    lines.append("")
                elif children:
                    # Only children, recurse
                    self._generate_hierarchy_rst_tabbed_hybrid(
                        children, lines, level + 1, tab_levels, max_level
                    )

    def _generate_hierarchy_rst_with_dropdowns(
        self, hierarchy: dict, lines: list, level: int = 0, max_level: int = 5
    ):
        """Generate RST with dropdown sections for deep nesting."""
        # Similar to collapsible but for use within hybrid mode
        list_markers = ["*", "-", "*", "-"]

        for model_name, model_info in hierarchy.items():
            title = model_info.get("title", model_name)
            model_ref = model_info.get("model", model_name)
            children = model_info.get("children", {})
            simple_fields = model_info.get("simple_fields", [])

            if level >= max_level:
                return

            # Count non-ref fields
            field_count = len([f for f in simple_fields if f["name"] != "ref"])

            # Indent for nested content
            indent = "  " * level
            marker = list_markers[min(level, len(list_markers) - 1)]

            # Create the main entry
            lines.append(f"{indent}{marker} :doc:`{title} <{model_ref.lower()}>`")
            lines.append("")

            # Process children and fields
            if level + 1 < max_level:
                next_indent = "  " * (level + 1)

                # Handle simple fields with dropdowns for many fields
                if field_count > 0:
                    if field_count > 10:  # Use dropdown for many fields
                        lines.extend(
                            self._format_collapsible_fields(simple_fields, next_indent)
                        )
                    else:
                        # Normal list for few fields
                        field_lines = self._format_field_list(
                            simple_fields, next_indent, 0
                        )
                        lines.extend(field_lines)
                        lines.append("")

                # Recursively process nested items
                if children:
                    self._generate_hierarchy_rst_with_dropdowns(
                        children, lines, level + 1, max_level
                    )

    def _categorize_models(self) -> dict[str, list[str]]:
        """Categorize models based on their names and relationships matching the YAML hierarchy."""
        categories = {
            "root": [],
            "model_config": [],
            "site_structure": [],
            "site_properties_params": [],  # Parameters nested under site.properties
            "surfaces": [],
            "initial_states": [],
            "profiles": [],
            "utility": [],
        }

        for model_name in self.models:
            model_lower = model_name.lower()

            # Root models
            if model_name in {"Model", "Site", "SUEWSConfig"}:
                categories["root"].append(model_name)
            # Model configuration (under model: control, physics, output)
            elif model_name in {"ModelControl", "ModelPhysics", "OutputControl"}:
                categories["model_config"].append(model_name)
            # Site structure components (direct children of site)
            elif model_name in {"SiteProperties", "LandCover", "InitialStates"}:
                categories["site_structure"].append(model_name)
            # Surface properties (nested under land_cover)
            elif "properties" in model_lower and model_name not in {
                "SiteProperties",
                "StEBBSProperties",
            }:
                categories["surfaces"].append(model_name)
            # Initial states (for surfaces)
            elif "initialstate" in model_lower:
                categories["initial_states"].append(model_name)
            # Profiles (temporal variations)
            elif "profile" in model_lower:
                categories["profiles"].append(model_name)
            # Utility types
            elif model_name in {"RefValue", "Reference"}:
                categories["utility"].append(model_name)
            # Site properties parameters (nested under site.properties like conductance, irrigation, etc.)
            # Building/material layers (also under site.properties)
            elif any(
                x in model_lower
                for x in (
                    "conductance",
                    "irrigation",
                    "anthropogenic",
                    "lumps",
                    "spartacus",
                    "stebbs",
                    "snow",
                    "water",
                    "storage",
                    "lai",
                    "co2",
                    "ohm",
                    "emissions",
                    "layer",
                    "thermal",
                    "vertical",
                    "params",
                    "coefficient",
                )
            ):
                categories["site_properties_params"].append(model_name)
            # Default to site properties params
            else:
                categories["site_properties_params"].append(model_name)

        # Remove empty categories
        return {k: v for k, v in categories.items() if v}


def main():
    """Run the RST generator."""
    # Parse command line arguments
    parser = argparse.ArgumentParser(
        description="Generate RST documentation for SUEWS data models"
    )
    parser.add_argument(
        "--include-internal",
        action="store_true",
        help="Include internal/developer options in documentation",
    )
    parser.add_argument(
        "--output-dir",
        type=Path,
        help="Output directory for RST files (default: docs/source/inputs/yaml/config-reference)",
    )
    parser.add_argument(
        "--save-json", type=Path, help="Save intermediate JSON to file for debugging"
    )
    parser.add_argument(
        "--mode",
        choices=["preview", "production"],
        default="production",
        help="Generation mode: preview (multiple styles) or production (single style)",
    )
    parser.add_argument(
        "--style",
        choices=["simple", "dropdown", "compact", "tabbed", "hybrid"],
        default="hybrid",
        help="Style to use in production mode (default: hybrid)",
    )
    parser.add_argument(
        "--load-json",
        type=Path,
        help="Load documentation from saved JSON file instead of extracting",
    )

    args = parser.parse_args()

    # Set output directory
    if args.output_dir:
        output_dir = args.output_dir
    else:
        docs_source_path = PROJECT_ROOT / "docs" / "source"
        output_dir = docs_source_path / "inputs" / "yaml" / "config-reference"

    # Extract or load documentation
    if args.load_json:
        print(f"Loading documentation from {args.load_json}")
        with open(args.load_json, encoding="utf-8") as f:
            doc_data = json.load(f)
    else:
        print("Extracting documentation from data models...")
        extractor = ModelDocExtractor()
        doc_data = extractor.extract_all_models(include_internal=args.include_internal)

        # Optionally save JSON
        if args.save_json:
            print(f"Saving documentation to {args.save_json}")
            extractor.save_json(doc_data, args.save_json)

    # Generate RST files
    print(f"Generating RST files in {output_dir}...")
    print(
        f"Mode: {args.mode}, Style: {args.style if args.mode == 'production' else 'all styles'}"
    )
    generator = RSTGenerator(doc_data)
    generator.generate_all_rst(output_dir, mode=args.mode, style=args.style)

    print("\nRST generation complete!")
    print(f"Files written to: {output_dir}")

    if args.mode == "preview":
        print("\nPreview mode generated:")
        print("  - index.rst: Navigation page with style selection")
        print("  - index-simple.rst: Simple nested list style")
        print("  - index-dropdown.rst: Mixed dropdown style")
        print("  - index-compact.rst: Compact style with aggressive collapsing")
        print("  - index-tabbed.rst: Tabbed layout style")
        print(
            "  - index-hybrid.rst: Hybrid style with tabs and dropdowns (recommended)"
        )
    print(
        "\nNote: Remember to update any references from 'schema' to 'config-reference' in other documentation files."
    )


if __name__ == "__main__":
    main()
