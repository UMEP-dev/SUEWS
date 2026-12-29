"""Descriptions shared by physics options."""

from enum import Enum
import inspect


def _enum_description(enum_class: type[Enum]) -> str:
    """
    Extract and format enum docstring for Field description.

    This makes enum docstrings the single source of truth for method documentation.
    The docstring is formatted to work with both RTD and JSON Schema generation.

    Args:
        enum_class: The Enum class to extract documentation from

    Returns:
        Formatted description string suitable for Field(description=...)
    """
    if not enum_class.__doc__:
        return ""

    # Clean and extract docstring
    doc = inspect.cleandoc(enum_class.__doc__)

    # Split into summary and options
    lines = doc.split("\n")

    # Find the summary (first paragraph before blank line or options)
    summary_lines = []
    option_lines = []
    in_options = False

    for line in lines:
        if not line.strip():
            in_options = True
            continue
        if in_options:
            option_lines.append(line.strip())
        else:
            summary_lines.append(line.strip())

    summary = " ".join(summary_lines)

    # Format options for Field description
    # Expected format for doc_utils: "0 (NAME) = Description; 1 (NAME2) = Description2"
    if option_lines:
        import re

        options_formatted = []

        for opt_line in option_lines:
            # Handle patterns like "0: NAME - Description" or "1-3: Description"
            # Extract: number(s), name, and description
            match = re.match(r"^(\d+(?:-\d+)?)\s*:\s*(\w+)\s*-\s*(.+)$", opt_line)
            if match:
                num, name, desc = match.groups()
                # Format as: "NUMBER (NAME) = Description"
                options_formatted.append(f"{num} ({name}) = {desc}")

        if options_formatted:
            options_text = "; ".join(options_formatted)
            return f"{summary} Options: {options_text}"

    return summary
