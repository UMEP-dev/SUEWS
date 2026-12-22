"""Validation utilities for SUEWS data models."""

from typing import List, Dict


def check_missing_params(
    params_dict: Dict[str, str], instance: object, category: str, impact: str
) -> List[str]:
    """
    Check for missing parameters and return list of missing ones.

    Args:
        params_dict: Dictionary of parameter_name: description
        instance: Object instance to check parameters on
        category: Category of parameters
        impact: What will be affected

    Returns:
        List of missing parameter descriptions
    """
    missing_params = []

    for param_name, description in params_dict.items():
        value = getattr(instance, param_name)

        # Check if value is None or if it's a RefValue with None value
        is_missing = False
        if value is None:
            is_missing = True
        elif hasattr(value, "value") and hasattr(value, "ref"):
            # This is likely a RefValue object
            if value.value is None:
                is_missing = True

        if is_missing:
            missing_params.append(f"{param_name} ({description})")

    return missing_params
