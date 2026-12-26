"""One description of a building's walls, roof, windows and ground floor (gh#3318).

Each element is a list of layers from outside to inside. The same materials
are entered in three other places, one for each storage heat route that reads
them; no scheme reads this block yet.
"""

from math import isfinite
from typing import Annotated, Any, Optional

from pydantic import ConfigDict, Field, field_validator

from .type import (
    DataModelBase,
    FlexibleRefValue,
    Reference,
    RefValue,
    reject_bool_input,
)


class EnvelopeMaterial(DataModelBase):
    """Density and specific heat capacity of a building material."""

    model_config = ConfigDict(title="Envelope Material")

    density: FlexibleRefValue(float) = Field(
        description="Density of the material [kg m-3]",
        json_schema_extra={"unit": "kg m-3", "display_name": "Density"},
        gt=0.0,
    )
    specific_heat_capacity: FlexibleRefValue(float) = Field(
        description="Specific heat capacity of the material [J kg-1 K-1]",
        json_schema_extra={
            "unit": "J kg-1 K-1",
            "display_name": "Specific Heat Capacity",
        },
        gt=0.0,
    )

    ref: Optional[Reference] = None

    @field_validator(
        "density",
        "specific_heat_capacity",
        "thickness",
        "conductivity",
        mode="before",
        check_fields=False,
    )
    @classmethod
    def _refuse_boolean(cls, value: Any, info) -> Any:
        """Refuse a boolean, which Pydantic would take as 1 or 0."""
        return reject_bool_input(value, info.field_name)

    @field_validator(
        "density",
        "specific_heat_capacity",
        "thickness",
        "conductivity",
        check_fields=False,
    )
    @classmethod
    def _refuse_infinity(cls, value: Any, info) -> Any:
        """Refuse infinity, which is above zero but is no material."""
        number = value.value if isinstance(value, RefValue) else value
        if number is not None and not isfinite(number):
            raise ValueError(f"{info.field_name} must be a finite number")
        return value


class EnvelopeLayer(EnvelopeMaterial):
    """One layer of a wall, roof, window or ground floor."""

    model_config = ConfigDict(title="Envelope Layer")

    thickness: FlexibleRefValue(float) = Field(
        description="Thickness of the layer [m]",
        json_schema_extra={"unit": "m", "display_name": "Thickness"},
        gt=0.0,
    )
    conductivity: FlexibleRefValue(float) = Field(
        description="Thermal conductivity of the material [W m-1 K-1]",
        json_schema_extra={"unit": "W m-1 K-1", "display_name": "Conductivity"},
        gt=0.0,
    )
    insulation: bool = Field(
        default=False,
        description=(
            "Whether this is the insulation layer of the element; at most one "
            "layer of an element can be"
        ),
        json_schema_extra={"unit": None, "display_name": "Insulation Layer"},
    )


#: The layers of one element, from outside to inside.
ElementLayers = Annotated[list[EnvelopeLayer], Field(min_length=1)]


class BuildingEnvelope(DataModelBase):
    """Materials of the building, each element given once as a list of layers.

    The layers of an element run from outside to inside. An element that is
    left out keeps the inputs that each scheme reads elsewhere.
    """

    model_config = ConfigDict(title="Building Envelope")

    wall: Optional[ElementLayers] = Field(
        default=None,
        description="Layers of the external wall, from outside to inside",
        json_schema_extra={"display_name": "Wall Layers"},
    )
    roof: Optional[ElementLayers] = Field(
        default=None,
        description="Layers of the roof, from outside to inside",
        json_schema_extra={"display_name": "Roof Layers"},
    )
    window: Optional[ElementLayers] = Field(
        default=None,
        description="Layers of the windows, from outside to inside",
        json_schema_extra={"display_name": "Window Layers"},
    )
    ground_floor: Optional[ElementLayers] = Field(
        default=None,
        description="Layers of the ground floor, from the ground to the room above",
        json_schema_extra={"display_name": "Ground Floor Layers"},
    )
    internal_mass: Optional[EnvelopeMaterial] = Field(
        default=None,
        description="Material of the internal mass",
        json_schema_extra={"display_name": "Internal Mass Material"},
    )
    wall_by_height: Optional[list[ElementLayers]] = Field(
        default=None,
        description=(
            "Layers of the external wall in each layer of vertical_layers, "
            "lowest first, where they differ with height"
        ),
        json_schema_extra={"display_name": "Wall Layers by Height"},
    )
    roof_by_height: Optional[list[ElementLayers]] = Field(
        default=None,
        description=(
            "Layers of the roof in each layer of vertical_layers, lowest "
            "first, where they differ with height"
        ),
        json_schema_extra={"display_name": "Roof Layers by Height"},
    )

    ref: Optional[Reference] = None
