"""One description of a building's walls, roof, windows and ground floor (gh#3318).

Each element is a list of layers from outside to inside. The same materials
are entered in three other places, one for each storage heat route that reads
them. EHC takes the layers of the roofs and walls from this block with SPARTACUS
radiation (gh#3319), and the slab of the building without it (gh#3320); the
other routes do not read it yet.
"""

from math import isfinite
from typing import Annotated, Any, Optional

from pydantic import ConfigDict, Field, field_validator

from .provides_to import goes_into, nothing, replacing
from .read_when import (
    NET_RADIATION,
    SPARTACUS_NET_RADIATION,
    STORAGE_HEAT,
    gt,
    is_in,
    land_cover_sfr,
    never,
    read_when,
)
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
        json_schema_extra={
            "unit": None,
            "display_name": "Insulation Layer",
            "read_when": never(),
            "provides_to": replacing(
                nothing("only checked: at most one layer of an element"),
                goes_into("storage_heat.ehc.envelope_layers"),
            ),
        },
    )


def _by_height_read() -> dict[str, Any]:
    """Read condition of a list by height: only SPARTACUS tells heights apart."""
    return read_when([
        is_in(STORAGE_HEAT, "ehc"),
        is_in(NET_RADIATION, *SPARTACUS_NET_RADIATION),
    ])


#: Why nothing takes the elements that only stand in the block.
_NO_SCHEME_YET = "no scheme reads this element of the envelope yet"


def _whole_element() -> list[dict[str, Any]]:
    """Return what takes the layers of the wall and of the roof.

    With SPARTACUS each roof and wall gets them, unless the list by height gives
    others. Without it they make up the slab of the building, if there is one and
    both elements are given; a read condition cannot ask what a list holds.
    """
    return [
        goes_into(
            "storage_heat.ehc.envelope_layers",
            when=read_when(
                is_in(NET_RADIATION, *SPARTACUS_NET_RADIATION),
                gt(land_cover_sfr("bldgs"), 0.0),
            ),
        )
    ]


def _element_by_height() -> list[dict[str, Any]]:
    """Return what takes a list by height: roofs and walls that SPARTACUS tells apart."""
    return [
        goes_into(
            "storage_heat.ehc.envelope_layers",
            when=read_when(is_in(NET_RADIATION, *SPARTACUS_NET_RADIATION)),
        )
    ]


#: The layers of one element, from outside to inside.
ElementLayers = Annotated[list[EnvelopeLayer], Field(min_length=1)]


class BuildingEnvelope(DataModelBase):
    """Materials of the building, each element given once as a list of layers.

    The layers of an element run from outside to inside. An element that is
    left out keeps the inputs that each scheme reads elsewhere.
    """

    # An element that states no condition is read by no scheme yet. The rule
    # ``building_envelope_unused`` warns when a run reads none of those given.
    model_config = ConfigDict(
        title="Building Envelope", json_schema_extra={"read_when": never()}
    )

    wall: Optional[ElementLayers] = Field(
        default=None,
        description="Layers of the external wall, from outside to inside",
        json_schema_extra={
            "display_name": "Wall Layers",
            "read_when": read_when(is_in(STORAGE_HEAT, "ehc")),
            "required_when": never(),  # other blocks can give the layers
            "provides_to": _whole_element(),
        },
    )
    roof: Optional[ElementLayers] = Field(
        default=None,
        description="Layers of the roof, from outside to inside",
        json_schema_extra={
            "display_name": "Roof Layers",
            "read_when": read_when(is_in(STORAGE_HEAT, "ehc")),
            "required_when": never(),  # other blocks can give the layers
            "provides_to": _whole_element(),
        },
    )
    window: Optional[ElementLayers] = Field(
        default=None,
        description="Layers of the windows, from outside to inside",
        json_schema_extra={
            "display_name": "Window Layers",
            "provides_to": nothing(_NO_SCHEME_YET),
        },
    )
    ground_floor: Optional[ElementLayers] = Field(
        default=None,
        description="Layers of the ground floor, from the ground to the room above",
        json_schema_extra={
            "display_name": "Ground Floor Layers",
            "provides_to": nothing(_NO_SCHEME_YET),
        },
    )
    internal_mass: Optional[EnvelopeMaterial] = Field(
        default=None,
        description="Material of the internal mass",
        json_schema_extra={
            "display_name": "Internal Mass Material",
            "provides_to": nothing(_NO_SCHEME_YET),
        },
    )
    wall_by_height: Optional[list[ElementLayers]] = Field(
        default=None,
        description=(
            "Layers of the external wall in each layer of vertical_layers, "
            "lowest first, where they differ with height"
        ),
        json_schema_extra={
            "display_name": "Wall Layers by Height",
            "read_when": _by_height_read(),
            "required_when": never(),  # vertical_layers can give the layers
            "provides_to": _element_by_height(),
        },
    )
    roof_by_height: Optional[list[ElementLayers]] = Field(
        default=None,
        description=(
            "Layers of the roof in each layer of vertical_layers, lowest "
            "first, where they differ with height"
        ),
        json_schema_extra={
            "display_name": "Roof Layers by Height",
            "read_when": _by_height_read(),
            "required_when": never(),  # vertical_layers can give the layers
            "provides_to": _element_by_height(),
        },
    )

    ref: Optional[Reference] = None
