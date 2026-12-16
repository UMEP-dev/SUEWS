"""
SUEWS Output Variable RST Generator.

This script generates reStructuredText (.rst) files for SUEWS output variables.
It uses the OutputVariableRegistry to extract variable documentation and formats it as RST.

To run this script, navigate to the `docs/` directory and execute:
    python generate_output_variable_rst.py
"""

import argparse
from pathlib import Path
import re
import sys
from typing import Any

# Import supy - it must be installed (via make dev) for docs to build
PROJECT_ROOT = Path(__file__).resolve().parent.parent

try:
    from supy.data_model.output import OUTPUT_REGISTRY
    from supy.data_model.output.variables import OutputGroup
except ImportError as e:
    print(
        "ERROR: Cannot import supy. Documentation build requires supy to be installed.",
        file=sys.stderr,
    )
    print("Please run: make dev", file=sys.stderr)
    print(f"Import error: {e}", file=sys.stderr)
    sys.exit(1)


SOURCE_HEADER = (
    ":doc-source: generated\n:doc-generator: docs/generate_output_variable_rst.py\n\n"
)


class OutputVariableRSTGenerator:
    """Generate RST documentation from output variable registry."""

    def __init__(self):
        """Initialize the RST generator."""
        self.registry = OUTPUT_REGISTRY
        self.groups = tuple(
            dict.fromkeys(
                OutputGroup(variable.group) for variable in self.registry.variables
            )
        )

    VALID_STYLES = frozenset({"simple", "tabbed", "dropdown"})

    def generate_all_rst(self, output_dir: Path, style: str = "tabbed") -> None:
        """
        Generate RST files for all output variable groups.

        Args:
            output_dir: Directory to write RST files to
            style: Style to use ("simple", "tabbed", "dropdown")

        Raises:
            ValueError: If style is not one of the valid options
        """
        if style not in self.VALID_STYLES:
            raise ValueError(
                f"Invalid style '{style}'. Must be one of: {', '.join(sorted(self.VALID_STYLES))}"
            )

        output_dir.mkdir(parents=True, exist_ok=True)

        # Generate RST for each output group
        for group in self.groups:
            variables = self.registry.by_group(group)
            if not variables:
                continue

            rst_content = self._format_group(group, variables)
            rst_file = output_dir / f"{group.value.lower()}.rst"

            with open(rst_file, "w", encoding="utf-8") as f:
                f.write(SOURCE_HEADER + rst_content)

            print(f"Generated: {rst_file}")

        # Generate index file
        if style == "simple":
            index_content = self._generate_index_simple()
        elif style == "dropdown":
            index_content = self._generate_index_dropdown()
        else:  # tabbed (default)
            index_content = self._generate_index_tabbed()

        index_content += self._output_metadata_reference()
        index_file = output_dir / "index.rst"
        with open(index_file, "w", encoding="utf-8") as f:
            f.write(SOURCE_HEADER + index_content)
        print(f"Generated: {index_file} (style: {style})")

        print(f"\nGenerated documentation for {len(self.groups)} output groups")
        print(f"Total variables documented: {len(self.registry.variables)}")

    @staticmethod
    def _output_metadata_reference() -> str:
        """Document writer projections alongside the registry reference."""
        return """

Units in saved output
---------------------

The output registry owns units, time operations and temperature kinds. Writers
convert per-step water fluxes to interval-mean rates in ``kg m-2 s-1``.
DailyState water columns remain daily totals in ``mm`` with ``time: sum``.
These serialisation annotations sit outside the output contract catalogue and
need no independent contract release. The catalogue version is recorded as
``output_contract_version`` and the SuPy release that wrote the file as
``supy_version``.

Every text output table has a neighbouring ``<filename>.units.json`` file.
Sidecars are auxiliary files; save methods retain their primary-file return lists.
Its ``columns`` object uses the exact table headers, including date coordinates.
Each known column contains ``units``, ``cell_methods``, ``description`` (the long
registry description), ``interval`` and, where set, ``units_metadata``.
Unregistered columns contain ``{"status": "unknown"}``; units are never guessed.

Parquet output carries the same strings in each data field's Arrow metadata,
and ``output_contract_version`` and ``supy_version`` in the file schema metadata. This applies to
whole files and every part of a streamed output folder. Pandas index metadata
is retained. Final-state and run-summary Parquet files have different schemas
and are not output-registry tables.

The interval comes from the writer's output frequency, after resampling.
For example, hourly Rain has ``units: kg m-2 s-1``, ``interval: 1 hour`` and
``cell_methods: time: mean (interval: 1 hour)``. Native five-minute output uses
``5 minutes``. DailyState water totals describe the ``covered day``; other
DailyState statistics retain ``1 day`` and point values retain ``time: point``.
``Rain_daily`` and the daily water use (``WU_<veg>_total``, ``WU_<veg>_auto`` and
``WU_<veg>_manual``) keep the
model's raw sums, including a partial first day, and sum when resampled; a run
ending part-way through a day writes no row for that day.
Their coverage is informational: ``daily_coverage_s`` in text sidecars and
``supy_output_daily_coverage_s`` in Parquet attrs never divide the totals.
Amount requests (``mm``, ``m``, ``kg m-2``) are accepted; rate units are rejected.
An interval qualifies a time operation, not the physical unit string.
Legacy native-step Parquet calls without model state cannot supply an interval;
they omit it rather than infer a timestep from the index.

``output.units[("SUEWS", "Rain")]`` returns the unit string. The read-only
``output.units.metadata`` mapping exposes the same CF fields, including
``units_metadata`` for temperature kind. Its interval describes the held rows
(or the configured written frequency for streamed output). A resampled output
object reports its new interval. Without run context, its interval is unknown.
Both levels of the metadata mapping are read-only.

.. code-block:: python

   import json
   import pyarrow.parquet as pq

   schema = pq.read_schema("site_SUEWS_output.parquet")
   field_metadata = schema.field(0).metadata
   with open("site1_2012_SUEWS_60.txt.units.json", encoding="utf-8") as stream:
       units = json.load(stream)["columns"]["Rain"]
"""

    def _format_group(self, group: OutputGroup, variables: list) -> str:
        """Format a single output group as RST."""
        lines = []

        # Add meta tags
        group_name = group.value
        lines.extend([
            ".. meta::",
            f"   :description: SUEWS {group_name} output variables",
            f"   :keywords: SUEWS, output, {group_name.lower()}, variables",
            "",
        ])

        # Add reference label and index
        group_lower = group_name.lower()
        lines.extend([
            f".. _{group_lower}_output:",
            "",
            ".. index::",
            f"   single: {group_name} (output group)",
            f"   single: Output; {group_name}",
            "",
        ])

        # Add title
        title = f"{group_name} Output Variables"
        lines.append(title)
        lines.append("=" * len(title))
        lines.append("")

        # Add group description
        group_desc = self._get_group_description(group)
        if group_desc:
            lines.append(group_desc)
            lines.append("")

        # Add variable count summary
        lines.append(f"This group contains {len(variables)} output variables.")
        lines.append("")

        # Preserve registry order: it defines each variable's contract ordinal.
        for var in variables:
            lines.extend(self._format_variable(var))
            lines.append("")  # Blank line between variables

        return "\n".join(lines)

    def _format_variable(self, var: Any) -> list[str]:
        """Format a single variable as RST."""
        lines = []

        # Get group value (handle both enum and string)
        group_val = var.group.value if hasattr(var.group, "value") else var.group

        # Add index entries
        lines.extend([
            ".. index::",
            f"   single: {var.name} (output variable)",
            f"   single: {group_val}; {var.name}",
            "",
        ])

        # Use output:variable directive to avoid namespace collisions with input params
        # See GitHub issue #1031 for context
        lines.append(f".. output:variable:: {var.name}")
        lines.append("")

        # Add description
        if var.description:
            lines.append(f"   {var.description}")
            lines.append("")

        # Add metadata
        # Skip Unit for datetime variables (they're temporal indices, not physical quantities)
        is_datetime = group_val.lower() == "datetime"

        # Unit
        if var.unit and not is_datetime:
            formatted_unit = self._format_unit(var.unit)
            lines.append(f"   :Unit: {formatted_unit}")

        # Aggregation method
        agg_desc = self._get_aggregation_description(var.aggregation)
        lines.append(f"   :Aggregation: {agg_desc}")

        return lines

    @staticmethod
    def _format_unit(unit: str) -> str:
        """Format units for RST display."""
        if not unit:
            return unit

        # Normalise hyphen-style exponents to caret-style for consistent processing.
        # Convert patterns like "m-2" to "m^-2", "s-1" to "s^-1", "m2" to "m^2", etc.
        #
        # ORDER MATTERS: Process negative exponents first (e.g., "m-2" -> "m^-2"),
        # then positive exponents. This prevents the positive pattern from incorrectly
        # matching the "2" in "m-2" before the hyphen is processed.
        #
        # Match letter followed by hyphen and digit(s) for negative exponents
        unit = re.sub(r"([a-zA-Z])(\d*)-(\d+)", r"\1\2^-\3", unit)
        # Match letter followed directly by digit(s) for positive exponents (e.g., m2 -> m^2)
        # The (?!\^) lookahead prevents double-conversion of already-processed patterns
        unit = re.sub(r"([a-zA-Z])(\d+)(?!\^)", r"\1^\2", unit)

        # Convert to RST substitution format for proper rendering
        unit = (
            unit.replace("\u00b3", "^3").replace("\u00b2", "^2").replace("\u207b", "^-")
        )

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

                numerator = OutputVariableRSTGenerator._process_unit_part(numerator)
                denominator = OutputVariableRSTGenerator._process_unit_part(denominator)

                return f"{numerator} {denominator}"

        return OutputVariableRSTGenerator._process_unit_part(unit)

    # Known base units that can have exponents (exact matches only)
    # This ensures we don't accidentally match words like "moles^-1"
    KNOWN_BASE_UNITS = frozenset({
        "m",
        "mm",
        "km",  # length
        "s",  # time
        "kg",
        "g",  # mass
        "K",  # temperature
        "W",
        "J",  # energy/power
        "h",
        "d",
        "day",  # time (alternative)
        "cap",
        "ha",  # special (per capita, hectare)
    })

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

        if part in known_patterns:
            return f"|{part}|"

        # Handle compound units
        words = part.split()
        formatted = []
        for word in words:
            # Check if word is a known pattern or a valid unit with exponent
            # Extract base unit (part before ^) and check against known base units
            is_valid_unit_pattern = False
            if "^" in word:
                base_unit = word.split("^")[0]
                is_valid_unit_pattern = (
                    base_unit in OutputVariableRSTGenerator.KNOWN_BASE_UNITS
                )

            if word in known_patterns or is_valid_unit_pattern:
                formatted.append(f"|{word}|")
            else:
                formatted.append(word)

        return " ".join(formatted)

    @staticmethod
    def _get_aggregation_description(method: Any) -> str:
        """Get human-readable description of aggregation method."""
        # Handle both enum and string values
        if isinstance(method, str):
            method_val = method
        else:
            method_val = method.value if hasattr(method, "value") else str(method)

        descriptions = {
            "T": "Time (timestamp only, no aggregation)",
            "A": "Average (mean over period)",
            "S": "Sum (cumulative over period)",
            "L": "Last (final value in period)",
        }
        return descriptions.get(method_val, str(method))

    @staticmethod
    def _get_group_description(group: Any) -> str:
        """Get description for an output group."""
        # Handle both enum and string values
        if isinstance(group, str):
            group_val = group
        else:
            group_val = group.value if hasattr(group, "value") else str(group)

        descriptions = {
            "datetime": "Date and time information for output records.",
            "SUEWS": "Core SUEWS energy balance, water balance, and meteorological outputs.",
            "snow": "Snow-specific outputs for each surface type.",
            "ESTM": "Element Surface Temperature Model outputs.",
            "EHC": "Element Heat Capacity model outputs for building thermal layers.",
            "RSL": "Roughness Sublayer vertical profile outputs.",
            "BL": "Convective boundary layer model outputs. The boundary layer model is not called in this version, so this group is not produced.",
            "debug": "Debug and diagnostic outputs for model development.",
            "BEERS": "BEERS radiation model outputs.",
            "DailyState": "Daily accumulated state variables.",
            "SPARTACUS": "SPARTACUS radiation model outputs (experimental).",
            "STEBBS": "STEBBS model outputs (experimental).",
            "NHood": "Neighbourhood-scale outputs (experimental; not yet written by the kernel).",
        }
        return descriptions.get(group_val, "")

    def _generate_index_simple(self) -> str:
        """Generate simple index with nested lists."""
        lines = [
            ".. _output_variable_reference:",
            "",
            "Output Variable Reference",
            "=========================",
            "",
            "This reference documents all SUEWS output variables organised by output group.",
            "",
            "Output Groups",
            "-------------",
            "",
        ]

        # List all groups
        for group in self.groups:
            variables = self.registry.by_group(group)
            if not variables:
                continue

            group_name = group.value
            lines.append(
                f"* :doc:`{group_name} <{group_name.lower()}>` - {len(variables)} variables"
            )
            lines.append("")

        # Add toctree
        lines.extend([
            "",
            ".. toctree::",
            "   :hidden:",
            "   :maxdepth: 2",
            "",
        ])

        for group in self.groups:
            if self.registry.by_group(group):
                lines.append(f"   {group.value.lower()}")

        return "\n".join(lines)

    def _generate_index_dropdown(self) -> str:
        """Generate index with dropdown sections."""
        lines = [
            ".. _output_variable_reference:",
            "",
            "Output Variable Reference",
            "=========================",
            "",
            "This reference documents all SUEWS output variables organised by output group.",
            "",
            "Click on each group to see the available variables.",
            "",
        ]

        # Create dropdown for each group
        for group in self.groups:
            variables = self.registry.by_group(group)
            if not variables:
                continue

            group_name = group.value
            group_desc = self._get_group_description(group)

            lines.append(f".. dropdown:: {group_name} ({len(variables)} variables)")
            lines.append("   :class-container: sd-shadow-sm")
            lines.append("   :chevron: down-up")
            lines.append("")

            if group_desc:
                lines.append(f"   {group_desc}")
                lines.append("")

            lines.append(
                f"   :doc:`View {group_name} variables <{group_name.lower()}>`"
            )
            lines.append("")

        # Add toctree
        lines.extend([
            "",
            ".. toctree::",
            "   :hidden:",
            "   :maxdepth: 2",
            "",
        ])

        for group in self.groups:
            if self.registry.by_group(group):
                lines.append(f"   {group.value.lower()}")

        return "\n".join(lines)

    def _generate_index_tabbed(self) -> str:
        """Generate index with tabbed interface."""
        lines = [
            ".. _output_variable_reference:",
            "",
            "Output Variable Reference",
            "=========================",
            "",
            "This reference documents all SUEWS output variables organised by output group.",
            "",
            ".. tab-set::",
            "",
        ]

        # Create tab for each group
        for group in self.groups:
            variables = self.registry.by_group(group)
            if not variables:
                continue

            group_name = group.value
            group_desc = self._get_group_description(group)

            lines.append(f"   .. tab-item:: {group_name}")
            lines.append("")

            if group_desc:
                lines.append(f"      {group_desc}")
                lines.append("")

            lines.append(
                f"      **{len(variables)} variables** - :doc:`View details <{group_name.lower()}>`"
            )
            lines.append("")

        # Add toctree
        lines.extend([
            "",
            ".. toctree::",
            "   :hidden:",
            "   :maxdepth: 2",
            "",
        ])

        for group in self.groups:
            if self.registry.by_group(group):
                lines.append(f"   {group.value.lower()}")

        return "\n".join(lines)


def main():
    """Run the RST generator."""
    parser = argparse.ArgumentParser(
        description="Generate RST documentation for SUEWS output variables"
    )
    parser.add_argument(
        "--output-dir",
        type=Path,
        help="Output directory for RST files (default: docs/source/outputs/variables)",
    )
    parser.add_argument(
        "--style",
        choices=["simple", "dropdown", "tabbed"],
        default="tabbed",
        help="Style to use for index page (default: tabbed)",
    )

    args = parser.parse_args()

    # Set output directory
    if args.output_dir:
        output_dir = args.output_dir
    else:
        docs_source_path = PROJECT_ROOT / "docs" / "source"
        output_dir = docs_source_path / "outputs" / "variables"

    # Generate RST files
    print(f"Generating RST files in {output_dir}...")
    print(f"Style: {args.style}")
    generator = OutputVariableRSTGenerator()
    generator.generate_all_rst(output_dir, style=args.style)

    print("\nRST generation complete!")
    print(f"Files written to: {output_dir}")


if __name__ == "__main__":
    main()
