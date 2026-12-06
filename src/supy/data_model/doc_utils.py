"""
Documentation extraction utilities for SUEWS Pydantic data models.

This module provides model introspection and documentation extraction
capabilities that generate a JSON structure consumed by RST generators.
"""

import inspect
import json
from datetime import datetime
from enum import Enum
from pathlib import Path
from typing import Any, Dict, List, Optional, Set, Type, Union, get_args, get_origin

from pydantic import BaseModel
from pydantic.fields import FieldInfo

from .core.field_renames import (
    ARCHETYPEPROPERTIES_DEV12_RENAMES,
    ARCHETYPEPROPERTIES_DEV3_RENAMES,
    ARCHETYPEPROPERTIES_DEV6_RENAMES,
    ARCHETYPEPROPERTIES_DEV7_RENAMES,
    ARCHETYPEPROPERTIES_PASCAL_RENAMES,
    ARCHETYPEPROPERTIES_RENAMES,
    DECTRPROPERTIES_RENAMES,
    EVETRPROPERTIES_RENAMES,
    LAIPARAMS_RENAMES,
    MODELPHYSICS_DEV12_RENAMES,
    MODELPHYSICS_RENAMES,
    MODELPHYSICS_SUFFIX_RENAMES,
    MODELPHYSICS_SOIL_RENAMES,
    SNOWPARAMS_INTERMEDIATE_RENAMES,
    SNOWPARAMS_RENAMES,
    STEBBSPROPERTIES_DEV12_RENAMES,
    STEBBSPROPERTIES_DEV3_RENAMES,
    STEBBSPROPERTIES_DEV8_RENAMES,
    STEBBSPROPERTIES_RENAMES,
    SURFACEPROPERTIES_RENAMES,
    VEGETATEDSURFACEPROPERTIES_RENAMES,
)
from .core.read_when import READ_WHEN_KEY, REQUIRED_WHEN_KEY, describe_read_when

from .parameter_examples import get_parameter_examples


def _latest_legacy_names(
    *rename_tables_newest_first: dict[str, str],
) -> dict[str, str]:
    """Return the immediately preceding accepted name for each current field."""
    name_by_current: dict[str, str] = {}
    for rename_table in rename_tables_newest_first:
        names_in_table: dict[str, str] = {}
        for legacy_name, current_name in rename_table.items():
            if current_name in names_in_table:
                raise ValueError(
                    f"Multiple legacy names in one migration for {current_name}"
                )
            names_in_table[current_name] = legacy_name
        for current_name, legacy_name in names_in_table.items():
            name_by_current.setdefault(current_name, legacy_name)
    return name_by_current


_LEGACY_NAME_BY_MODEL: dict[str, dict[str, str]] = {
    "ModelPhysics": _latest_legacy_names(
        MODELPHYSICS_SOIL_RENAMES,
        MODELPHYSICS_DEV12_RENAMES,
        MODELPHYSICS_SUFFIX_RENAMES,
        MODELPHYSICS_RENAMES,
    ),
    "SurfaceProperties": _latest_legacy_names(SURFACEPROPERTIES_RENAMES),
    "LAIParams": _latest_legacy_names(LAIPARAMS_RENAMES),
    "VegetatedSurfaceProperties": _latest_legacy_names(
        VEGETATEDSURFACEPROPERTIES_RENAMES
    ),
    "EvetrProperties": _latest_legacy_names(EVETRPROPERTIES_RENAMES),
    "DectrProperties": _latest_legacy_names(DECTRPROPERTIES_RENAMES),
    "ArchetypeProperties": _latest_legacy_names(
        ARCHETYPEPROPERTIES_DEV12_RENAMES,
        ARCHETYPEPROPERTIES_DEV7_RENAMES,
        ARCHETYPEPROPERTIES_DEV6_RENAMES,
        ARCHETYPEPROPERTIES_DEV3_RENAMES,
        ARCHETYPEPROPERTIES_PASCAL_RENAMES,
        ARCHETYPEPROPERTIES_RENAMES,
    ),
    "StebbsProperties": _latest_legacy_names(
        STEBBSPROPERTIES_DEV12_RENAMES,
        STEBBSPROPERTIES_DEV8_RENAMES,
        STEBBSPROPERTIES_DEV3_RENAMES,
        STEBBSPROPERTIES_RENAMES,
    ),
    "SnowParams": _latest_legacy_names(
        SNOWPARAMS_INTERMEDIATE_RENAMES,
        SNOWPARAMS_RENAMES,
    ),
}


def _documentation_model_names(model_class: Type[BaseModel]) -> list[str]:
    """Return the model and its Pydantic bases from nearest to furthest."""
    return [
        base.__name__
        for base in model_class.__mro__
        if inspect.isclass(base) and issubclass(base, BaseModel)
    ]


def _legacy_name_for(model_names: list[str], field_name: str) -> Optional[str]:
    """Return the nearest model's immediately preceding field name."""
    return next(
        (
            name
            for model_name in model_names
            if (name := _LEGACY_NAME_BY_MODEL.get(model_name, {}).get(field_name))
        ),
        None,
    )


def _parameter_examples_for(
    model_names: list[str], field_name: str
) -> list[dict[str, Any]]:
    """Merge unique examples registered on a model or any of its bases."""
    examples = []
    seen_examples = set()
    for model_name in model_names:
        for example in get_parameter_examples(model_name, field_name):
            identity = json.dumps(example, sort_keys=True)
            if identity not in seen_examples:
                seen_examples.add(identity)
                examples.append(example)
    return examples


class ModelDocExtractor:
    """Extract documentation from Pydantic models into structured JSON format."""

    def __init__(self):
        self.visited_models: Set[str] = set()
        self.all_models: Dict[str, Type[BaseModel]] = {}
        self.internal_classes = {
            "HDD_ID",
            # Add other internal classes to skip
        }

    def extract_all_models(self, include_internal: bool = False) -> Dict[str, Any]:
        """
        Extract documentation from all discovered models.

        Args:
            include_internal: Whether to include internal/developer options

        Returns:
            Dictionary containing complete documentation structure
        """
        # Discover all models
        self._discover_models()

        # Extract documentation for each model
        models_doc = {}
        hierarchy = {"root": [], "tree": {}}

        for model_name, model_class in self.all_models.items():
            if model_name in self.internal_classes and not include_internal:
                continue

            model_doc = self._extract_model(model_class, include_internal)
            models_doc[model_name] = model_doc

            # Identify root models (not referenced by others)
            if self._is_root_model(model_name):
                hierarchy["root"].append(model_name)

        # Build hierarchy tree
        hierarchy["tree"] = self._build_hierarchy_tree(models_doc)

        return {
            "models": models_doc,
            "hierarchy": hierarchy,
            "metadata": {
                "generated_at": datetime.now().isoformat(),
                "total_models": len(models_doc),
                "total_fields": sum(len(m["fields"]) for m in models_doc.values()),
                "include_internal": include_internal,
            },
        }

    def _discover_models(self) -> None:
        """Discover all Pydantic models in the data_model package."""
        import importlib

        # Import through the proper supy package hierarchy
        modules_to_import = [
            "supy.data_model.core.type",
            "supy.data_model.core.profile",
            "supy.data_model.core.config",
            "supy.data_model.core.model",
            "supy.data_model.core.ohm",
            "supy.data_model.core.hydro",
            "supy.data_model.core.human_activity",
            "supy.data_model.core.state",
            "supy.data_model.core.surface",
            "supy.data_model.core.site",
        ]

        for module_name in modules_to_import:
            try:
                module = importlib.import_module(module_name)
                for name, obj in inspect.getmembers(module):
                    if (
                        inspect.isclass(obj)
                        and issubclass(obj, BaseModel)
                        and obj.__module__ == module.__name__
                    ):
                        self.all_models[name] = obj
            except ImportError as e:
                print(f"Warning: Could not import {module_name}: {e}")
                continue

    def _extract_model(
        self, model_class: Type[BaseModel], include_internal: bool
    ) -> Dict[str, Any]:
        """Extract documentation from a single model."""
        model_name = model_class.__name__

        # Prevent circular references
        if model_name in self.visited_models:
            return {"name": model_name, "circular_ref": True}

        self.visited_models.add(model_name)

        # Extract basic info
        model_doc = {
            "name": model_name,
            "title": self._get_model_title(model_class),
            "description": inspect.cleandoc(model_class.__doc__ or ""),
            "fields": [],
            "nested_models": [],
            "parent_models": [],
        }

        # Extract fields
        for field_name, field_info in model_class.model_fields.items():
            if self._should_skip_field(field_info, include_internal):
                continue

            field_doc = self._extract_field(
                field_name, field_info, model_class, include_internal
            )
            model_doc["fields"].append(field_doc)

            # Track nested models
            nested_model = field_doc.get("nested_model")
            if nested_model and nested_model not in model_doc["nested_models"]:
                model_doc["nested_models"].append(nested_model)

        # Clear visited for next model (but keep all_models)
        self.visited_models.discard(model_name)

        return model_doc

    def _extract_field(
        self,
        field_name: str,
        field_info: FieldInfo,
        model_class: Type[BaseModel],
        include_internal: bool,
    ) -> Dict[str, Any]:
        """Extract documentation from a single field."""
        model_name = model_class.__name__
        field_type = field_info.annotation

        field_doc = {
            "name": field_name,
            "type": self._get_type_string(field_type),
            "type_info": self._extract_type_info(field_type),
            "description": getattr(field_info, "description", ""),
            "is_required": self._is_required_field(field_info),
            "is_site_specific": self._is_site_specific(field_name, model_name),
        }

        metadata_model_names = _documentation_model_names(model_class)
        legacy_name = _legacy_name_for(metadata_model_names, field_name)
        if legacy_name:
            field_doc["legacy_name"] = legacy_name

        examples = _parameter_examples_for(metadata_model_names, field_name)
        if examples:
            field_doc["examples"] = examples

        # Extract default value
        default_info = self._extract_default(field_info)
        if default_info:
            field_doc.update(default_info)

        # Extract constraints
        constraints = self._extract_constraints(field_info, field_type)
        if constraints:
            field_doc["constraints"] = constraints

        # Extract unit and default description
        if isinstance(field_info.json_schema_extra, dict):
            unit = field_info.json_schema_extra.get("unit")
            if unit:
                field_doc["unit"] = unit

            conditional_unit = field_info.json_schema_extra.get("conditional_unit")
            if isinstance(conditional_unit, dict):
                field_doc["conditional_unit"] = conditional_unit

            default_description = field_info.json_schema_extra.get(
                "default_description"
            )
            if default_description:
                field_doc["default_description"] = default_description

            range_description = field_info.json_schema_extra.get("range_description")
            if range_description:
                field_doc["range_description"] = range_description

            # Extract relationship metadata
            relationships = {}
            for key in ["depends_on", "provides_to", "note"]:
                if key in field_info.json_schema_extra:
                    relationships[key] = field_info.json_schema_extra[key]
            if relationships:
                field_doc["relationships"] = relationships

        # The field's own read condition, or its class default, as text;
        # "always" adds nothing. The blocks that hold the field add their own
        # conditions, which the generated page says.
        extra = field_info.json_schema_extra
        read_when = extra.get(READ_WHEN_KEY) if isinstance(extra, dict) else None
        if read_when is None:
            class_extra = model_class.model_config.get("json_schema_extra")
            if isinstance(class_extra, dict):
                read_when = class_extra.get(READ_WHEN_KEY)
        text = describe_read_when(read_when) if isinstance(read_when, dict) else None
        if text and text != "always":
            field_doc.setdefault("relationships", {})[READ_WHEN_KEY] = text
        # The field's own presence condition (required_when), as text; it
        # holds only where the field is also read.
        required = extra.get(REQUIRED_WHEN_KEY) if isinstance(extra, dict) else None
        if isinstance(required, dict):
            field_doc.setdefault("relationships", {})[REQUIRED_WHEN_KEY] = (
                describe_read_when(required)
            )

        # Extract enum options
        enum_class = self._get_enum_class(field_info, field_type)
        if enum_class:
            options = self._extract_enum_options(
                field_info.description or "", enum_class, include_internal
            )
            if options:
                field_doc["options"] = options

        # Find nested model
        nested_model = self._find_nested_model(field_type)
        if nested_model:
            field_doc["nested_model"] = nested_model

        return field_doc

    def _extract_type_info(self, type_hint: Any) -> Dict[str, Any]:
        """Extract detailed type information."""
        origin = get_origin(type_hint)
        args = get_args(type_hint)

        type_info = {
            "origin": origin.__name__
            if origin and hasattr(origin, "__name__")
            else None,
            "args": [self._get_type_string(arg) for arg in args] if args else [],
            "is_optional": self._is_optional(type_hint),
            "is_list": origin in {list, List},
            "is_dict": origin in {dict, Dict},
            "is_union": origin is Union,
        }

        # Check for RefValue/FlexibleRefValue
        if origin and hasattr(origin, "__name__"):
            if origin.__name__ in {"RefValue", "FlexibleRefValue"}:
                type_info["is_ref_value"] = True
                type_info["ref_type"] = origin.__name__

        return type_info

    def _extract_default(self, field_info: FieldInfo) -> Optional[Dict[str, Any]]:
        """Extract default value information."""
        if (
            field_info.default is not None
            and field_info.default != inspect.Parameter.empty
        ):
            return self._serialize_value(field_info.default, "default")
        elif field_info.default_factory is not None:
            try:
                value = field_info.default_factory()
                return self._serialize_value(value, "default_factory")
            except:
                return {
                    "default_type": "default_factory",
                    "default": "Dynamically generated",
                }
        return None

    def _serialize_value(self, value: Any, default_type: str) -> Dict[str, Any]:
        """Serialize a value for JSON, handling complex types."""
        result = {"default_type": default_type}

        if isinstance(value, BaseModel):
            result["default"] = f"{value.__class__.__name__} object"
            result["is_complex"] = True
        elif isinstance(value, Enum):
            result["default"] = {"value": value.value, "name": value.name}
            result["is_enum"] = True
        elif isinstance(value, list) and value and isinstance(value[0], BaseModel):
            result["default"] = (
                f"List of {len(value)} {value[0].__class__.__name__} objects"
            )
            result["is_complex"] = True
        elif isinstance(value, (dict, list)) and len(str(value)) > 200:
            result["default"] = f"{type(value).__name__} with {len(value)} items"
            result["is_complex"] = True
        else:
            # Simple types
            result["default"] = value
            result["is_complex"] = False

        return result

    def _extract_constraints(
        self, field_info: FieldInfo, field_type: Any
    ) -> Optional[Dict[str, Any]]:
        """Extract field constraints."""
        constraints = {}

        # Pydantic v2 keeps ``Field(ge=..., max_length=...)`` bounds as
        # ``annotated_types`` objects in ``field_info.metadata`` (``Ge(ge=0)``),
        # not as attributes of ``FieldInfo``; read both places. A later metadata
        # item overrides an earlier one, as in Pydantic's own schema, so the
        # metadata is read last-first.
        sources = [*reversed(getattr(field_info, "metadata", ())), field_info]
        for attr in [
            "gt",
            "ge",
            "lt",
            "le",
            "multiple_of",
            "min_length",
            "max_length",
            "pattern",
        ]:
            for source in sources:
                val = getattr(source, attr, None)
                if val is not None:
                    constraints[attr] = val
                    break

        # Literal constraints
        origin = get_origin(field_type)
        args = get_args(field_type)

        from typing import Literal

        if origin is Literal:
            constraints["allowed_values"] = list(args)
        elif origin is Union:
            literal_values = []
            for arg in args:
                if get_origin(arg) is Literal:
                    literal_values.extend(get_args(arg))
            if literal_values:
                constraints["allowed_values"] = literal_values

        return constraints if constraints else None

    def _extract_enum_options(
        self, description: str, enum_class: Type[Enum], include_internal: bool
    ) -> List[Dict[str, Any]]:
        """Extract options from enum class and description."""
        if "Options:" not in description:
            return []

        import re

        options = []
        options_text = description.split("Options:", 1)[1].strip()

        for opt_text in options_text.split(";"):
            opt_text = opt_text.strip()
            if not opt_text:
                continue

            match = re.match(r"^(\d+(?:-\d+)?)\s*\(([^)]+)\)\s*=\s*(.+)$", opt_text)
            if match:
                num, name, desc = match.groups()

                # Check if internal
                if not include_internal and self._is_internal_option(num, enum_class):
                    continue

                options.append({
                    "value": num,
                    "name": name,
                    "description": desc.strip(),
                })

        return options

    def _is_internal_option(self, num: str, enum_class: Optional[Type[Enum]]) -> bool:
        """Check if an option is marked as internal."""
        if not enum_class:
            return False

        try:
            if "-" in num:
                start, end = map(int, num.split("-"))
                for v in range(start, end + 1):
                    for member in enum_class:
                        if member.value == v and getattr(member, "_internal", False):
                            return True
            else:
                for member in enum_class:
                    if member.value == int(num) and getattr(member, "_internal", False):
                        return True
        except:
            pass

        return False

    def _get_enum_class(
        self, field_info: FieldInfo, field_type: Any
    ) -> Optional[Type[Enum]]:
        """Extract enum class from field type."""
        origin = get_origin(field_type)
        args = get_args(field_type)

        # Check Union types
        if origin is Union:
            for arg in args:
                enum_class = self._get_enum_class(field_info, arg)
                if enum_class:
                    return enum_class

        # Check RefValue[EnumClass]
        if (
            origin
            and hasattr(origin, "__name__")
            and origin.__name__ in {"RefValue", "FlexibleRefValue"}
        ):
            if args and hasattr(args[0], "__bases__") and Enum in args[0].__bases__:
                return args[0]

        # Direct enum
        if hasattr(field_type, "__bases__") and Enum in field_type.__bases__:
            return field_type

        return None

    def _find_nested_model(self, field_type: Any) -> Optional[str]:
        """Find nested model name in field type."""
        origin = get_origin(field_type)
        args = get_args(field_type)

        # Check all possible types
        possible_types = [field_type]
        if args:
            possible_types.extend(args)

        # Check inside List/Dict
        for arg in args:
            if get_origin(arg) in {list, dict}:
                possible_types.extend(get_args(arg))

        for pt in possible_types:
            origin_pt = get_origin(pt) or pt
            if (
                hasattr(origin_pt, "__name__")
                and origin_pt.__name__ in self.all_models
                and issubclass(origin_pt, BaseModel)
            ):
                return origin_pt.__name__

        return None

    def _get_type_string(self, type_hint: Any) -> str:
        """Get string representation of type."""
        origin = get_origin(type_hint)
        args = get_args(type_hint)

        if origin is Union:
            if len(args) == 2 and type(None) in args:
                non_none = next(arg for arg in args if arg is not type(None))
                return f"Optional[{self._get_type_string(non_none)}]"
            return f"Union[{', '.join(self._get_type_string(arg) for arg in args)}]"
        elif origin is list:
            return f"List[{self._get_type_string(args[0])}]" if args else "List"
        elif origin is dict:
            if args and len(args) == 2:
                return f"Dict[{self._get_type_string(args[0])}, {self._get_type_string(args[1])}]"
            return "Dict"
        elif hasattr(type_hint, "__name__"):
            return type_hint.__name__
        else:
            return str(type_hint)

    def _get_model_title(self, model_class: Type[BaseModel]) -> str:
        """Get display title for model."""
        if hasattr(model_class, "model_config"):
            config = model_class.model_config
            if isinstance(config, dict) and "title" in config:
                return config["title"]

        # Default: convert name to title case
        name = model_class.__name__

        # Special case for SUEWS (keep as acronym)
        if name == "SUEWSConfig":
            return "SUEWS Config"

        # Insert spaces before capitals (but not for consecutive capitals)
        import re

        # This regex inserts space before capital letters that follow lowercase letters
        spaced = re.sub(r"([a-z])([A-Z])", r"\1 \2", name)
        # Also handle cases like "LAIParams" -> "LAI Params"
        spaced = re.sub(r"([A-Z]+)([A-Z][a-z])", r"\1 \2", spaced)
        return spaced.replace("_", " ").strip()

    def _should_skip_field(self, field_info: FieldInfo, include_internal: bool) -> bool:
        """Check if field should be skipped."""
        return (
            not include_internal
            and isinstance(field_info.json_schema_extra, dict)
            and field_info.json_schema_extra.get("internal_only", False)
        )

    def _is_required_field(self, field_info: FieldInfo) -> bool:
        """Check if field is required."""
        if (
            field_info.default is not None
            and field_info.default != inspect.Parameter.empty
        ):
            # Check for PydanticUndefined
            default_str = str(field_info.default)
            return (
                "PydanticUndefined" in default_str or "undefined" in default_str.lower()
            )
        return field_info.default is None and field_info.default_factory is None

    def _is_optional(self, type_hint: Any) -> bool:
        """Check if type is Optional."""
        origin = get_origin(type_hint)
        if origin is Union:
            args = get_args(type_hint)
            return type(None) in args
        return False

    def _is_site_specific(self, field_name: str, model_name: str) -> bool:
        """Check if field is site-specific."""
        site_patterns = [
            "lat",
            "lng",
            "longitude",
            "latitude",
            "alt",
            "altitude",
            "timezone",
            "area",
            "height",
            "width",
            "depth",
            "z",
            "z_meas",
            "tstep",
            "forcing",
            "output",
            "start_time",
            "end_time",
            "population",
            "traffic",
            "popdens",
            "albedo",
            "emissivity",
            "z0m_in",
            "zdm_in",
            "temp_c",
            "temp_s",
            "tsurf",
            "tair",
            "state_",
            "initial",
            "soilstore",
            "soil_moisture",
            "fraction",
            "frac",
            "lai",
            "veg_frac",
            "bldg_frac",
            "conductance",
            "resistance",
            "g_max",
            "g_min",
            "ohm",
            "qf",
            "qh",
            "qe",
            "qs",
            "qn",
            "bldg_height",
            "wall_area",
            "roof_area",
            "fai",
            "sathydraulicconduct",
        ]

        model_contexts = [
            "initialstate",
            "properties",
            "landcover",
            "modelcontrol",
            "site",
            "spartacus",
        ]

        field_lower = field_name.lower()
        model_lower = model_name.lower()

        return any(p in field_lower for p in site_patterns) or any(
            c in model_lower for c in model_contexts
        )

    def _is_root_model(self, model_name: str) -> bool:
        """Check if model is a root model."""
        # Simple heuristic: root models are typically named
        # Model, Site, or similar top-level names
        root_names = {"Model", "Site"}
        return model_name in root_names

    def _build_hierarchy_tree(self, models_doc: Dict[str, Dict]) -> Dict[str, Any]:
        """Build model hierarchy tree."""
        tree = {}

        for model_name, model_doc in models_doc.items():
            children = model_doc.get("nested_models", [])
            if children:
                tree[model_name] = children

        return tree

    def save_json(self, data: Dict[str, Any], filepath: Path) -> None:
        """Save extracted documentation to JSON file."""
        with open(filepath, "w", encoding="utf-8") as f:
            json.dump(data, f, indent=2, default=str)

    def load_json(self, filepath: Path) -> Dict[str, Any]:
        """Load documentation from JSON file."""
        with open(filepath, "r", encoding="utf-8") as f:
            return json.load(f)
