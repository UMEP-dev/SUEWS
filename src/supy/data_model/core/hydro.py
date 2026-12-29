from typing import Optional

import numpy as np
import pandas as pd
from pydantic import (
    ConfigDict,
    Field,
    PrivateAttr,
    ValidationInfo,
    field_validator,
    model_serializer,
)

from .expectation import Expect
from .field_names import bridge_columns
from .provides_to import nothing
from .read_when import SOIL_MOISTURE, gt, is_in, read_when
from .type import (
    DataModelBase,
    FlexibleRefValue,
    Reference,
    RefValue,
    SurfaceType,
)
from .unit_metadata import (
    ConditionalUnitCase,
    ConditionalUnitSpec,
    conditional_unit_extra,
)
from .value_use import ValueUse
from .water_provides_to import drainage_entries

# Water-distribution destinations each active surface (sfr > 0) must give when
# its waterdist block is supplied; an omitted block takes surface-specific
# defaults, and inactive surfaces (sfr == 0) may omit applicable destinations
# (raising sfr from 0 to > 0 without them fails before execution). Keyed by
# surface type value; the water surface has no distribution. Any destination
# outside a surface's tuple (self-routing or the opposite terminal field) is
# inapplicable: omit or set null (explicit numeric 0 is normalised to absent
# at YAML/model load; non-zero values or post-load mutations fail).
WATER_DISTRIBUTION_REQUIRED: dict[str, tuple[str, ...]] = {
    "paved": (
        "to_bldgs", "to_dectr", "to_evetr", "to_grass", "to_bsoil", "to_water",
        "to_runoff",
    ),
    "bldgs": (
        "to_paved", "to_dectr", "to_evetr", "to_grass", "to_bsoil", "to_water",
        "to_runoff",
    ),
    "dectr": (
        "to_paved", "to_bldgs", "to_evetr", "to_grass", "to_bsoil", "to_water",
        "to_soilstore",
    ),
    "evetr": (
        "to_paved", "to_bldgs", "to_dectr", "to_grass", "to_bsoil", "to_water",
        "to_soilstore",
    ),
    "grass": (
        "to_paved", "to_bldgs", "to_dectr", "to_evetr", "to_bsoil", "to_water",
        "to_soilstore",
    ),
    "bsoil": (
        "to_paved", "to_bldgs", "to_dectr", "to_evetr", "to_grass", "to_water",
        "to_soilstore",
    ),
}


def water_uses(surface: str) -> tuple[ValueUse, ...]:
    """Give what the water of *surface* and of its soil is held to."""
    return (
        ValueUse(
            "@water_routed",
            {to: f".waterdist.{to}" for to in WATER_DISTRIBUTION_REQUIRED[surface]},
            by="sums:total",
            when=read_when(gt(".sfr", 0.0)),
            at="src/suews/src/suews_phys_waterdist.f95:ReDistributeWater",
            in_words="the sum of the shares of its water that go to the other surfaces "
            "and to runoff (paved ground and buildings) or into the soil (the others)",
        ),
        ValueUse(
            "@soil_depth_metres",
            {"millimetres": ".soil_depth"},
            by="sums:metres",
            when=read_when([is_in(SOIL_MOISTURE, "observed"), gt(".sfr", 0.0)]),
            at="src/supy/util/_forcing.py:_extract_soil_obs_metadata",
        ),
        ValueUse(
            "@water_at_field_capacity",
            {"share": ".soil_field_capacity", "depth": ".soil_depth"},
            by="sums:water_in_soil",
            when=read_when([is_in(SOIL_MOISTURE, "observed"), gt(".sfr", 0.0)]),
            at="src/supy/util/_forcing.py:_extract_soil_obs_metadata",
        ),
    )


def expected_water() -> tuple[Expect, ...]:
    """Expect the water of a surface to drain, and all of it to go somewhere.

    A destination that the surface does not have is not read, so it is not judged.
    """
    return (
        Expect(
            "@water_routed",
            "within",
            (1.0 - 1e-5, 1.0 + 1e-5),
            when=read_when(gt(".sfr", 0.0)),
            names=".waterdist",
            check="water_distribution_routing",
        ),
        *(
            Expect(f".{name}", ">=", 0.0, check="numbers_not_negative")
            for name in (
                "wet_threshold",
                "soil_depth",
                "saturated_hydraulic_conductivity",
                "storage_drain_params.drain_coef_1",
                "storage_drain_params.drain_coef_2",
            )
        ),
        # The model has no default for how a surface drains.
        Expect(
            ".storage_drain_params",
            "given",
            when=read_when(gt(".sfr", 0.0)),
            check="drainage_blocks_present",
        ),
        # Without an equation the water stays on the surface.
        Expect(
            ".storage_drain_params.drain_eq",
            "one of",
            (1, 2, 3),
            when=read_when(gt(".sfr", 0.0)),
            warns=True,
            check="drainage_equation",
        ),
        Expect(".soil_store_capacity", ">=", 0.0, check="land_cover"),
        # An observed soil moisture is one value for the whole depth of the soil, and
        # the store has to fit into what the soil holds at field capacity.
        *(
            Expect(
                value,
                op,
                than,
                when=read_when([is_in(SOIL_MOISTURE, "observed"), gt(".sfr", 0.0)]),
                tolerance=tolerance,
                names=names,
                check="soil_observation_consistency",
            )
            for value, op, than, tolerance, names in (
                (".soil_depth", ">", 0.0, 0.0, None),
                (".soil_store_capacity", ">", 0.0, 0.0, None),
                (
                    "@soil_depth_metres",
                    "=",
                    "sites.*.properties.soil_observation.layer_depth",
                    1e-6,
                    ".soil_depth",
                ),
                (
                    "@water_at_field_capacity",
                    ">=",
                    ".soil_store_capacity",
                    0.0,
                    ".soil_field_capacity",
                ),
            )
        ),
    )


class WaterDistribution(DataModelBase):
    """Within-grid water routing fractions (required when sfr > 0). Inapplicable slots (self-routing or opposite terminal): 0 normalises to absent at load; non-zero or post-load edits fail.

    Each non-water surface routes surface drainage to the other six surfaces
    plus its terminal destination: ``to_runoff`` for impervious surfaces
    (``paved``, ``bldgs``) or ``to_soilstore`` for pervious surfaces
    (``evetr``, ``dectr``, ``grass``, ``bsoil``). The ``water`` surface has
    no ``waterdist`` block.

    Active surfaces (``sfr > 0``) require all seven applicable destinations
    to be finite fractions in ``[0, 1]`` summing to ``1.0`` when a
    ``waterdist`` block is supplied; omitting the entire ``waterdist`` block
    applies surface-specific defaults. Inactive surfaces (``sfr == 0``) may
    omit applicable destinations, and raising ``sfr`` from ``0`` to ``> 0``
    without supplying them fails before engine execution.

    Inapplicable destinations (self-routing ``to_<self>``, ``to_soilstore``
    on impervious surfaces, and ``to_runoff`` on pervious surfaces) should be
    omitted or set to null. At YAML or model load, an explicit numeric zero
    (``0``, ``0.0``, ``-0.0``, or ``{value: 0.0}``) in an inapplicable slot
    is normalised to absent (``None``) while non-zero, boolean, or invalid
    values fail. After loading, introducing any inapplicable destination by
    in-place mutation (including ``0.0``) fails before engine execution.
    """

    model_config = ConfigDict(title="Water Distribution")

    # Optional fields for all possible distributions
    to_paved: Optional[FlexibleRefValue(float)] = Field(
        None,
        description=(
            "Fraction to paved surfaces (other non-water surfaces; required "
            "when sfr > 0). Self-routing on paved is inapplicable: 0 normalises "
            "to absent at load; non-zero or post-load edits fail."
        ),
        json_schema_extra={"unit": "1", "display_name": "To Paved"},
        ge=0,
        le=1,
    )
    to_bldgs: Optional[FlexibleRefValue(float)] = Field(
        None,
        description=(
            "Fraction to building surfaces (other non-water surfaces; required "
            "when sfr > 0). Self-routing on bldgs is inapplicable: 0 normalises "
            "to absent at load; non-zero or post-load edits fail."
        ),
        json_schema_extra={"unit": "1", "display_name": "To Buildings"},
        ge=0,
        le=1,
    )
    to_dectr: Optional[FlexibleRefValue(float)] = Field(
        None,
        description=(
            "Fraction to deciduous trees (other non-water surfaces; required "
            "when sfr > 0). Self-routing on dectr is inapplicable: 0 normalises "
            "to absent at load; non-zero or post-load edits fail."
        ),
        json_schema_extra={
            "unit": "1",
            "display_name": "To Deciduous Trees",
        },
        ge=0,
        le=1,
    )
    to_evetr: Optional[FlexibleRefValue(float)] = Field(
        None,
        description=(
            "Fraction to evergreen trees (other non-water surfaces; required "
            "when sfr > 0). Self-routing on evetr is inapplicable: 0 normalises "
            "to absent at load; non-zero or post-load edits fail."
        ),
        json_schema_extra={
            "unit": "1",
            "display_name": "To Evergreen Trees",
        },
        ge=0,
        le=1,
    )
    to_grass: Optional[FlexibleRefValue(float)] = Field(
        None,
        description=(
            "Fraction to grass surfaces (other non-water surfaces; required "
            "when sfr > 0). Self-routing on grass is inapplicable: 0 normalises "
            "to absent at load; non-zero or post-load edits fail."
        ),
        json_schema_extra={"unit": "1", "display_name": "To Grass"},
        ge=0,
        le=1,
    )
    to_bsoil: Optional[FlexibleRefValue(float)] = Field(
        None,
        description=(
            "Fraction to bare soil surfaces (other non-water surfaces; required "
            "when sfr > 0). Self-routing on bsoil is inapplicable: 0 normalises "
            "to absent at load; non-zero or post-load edits fail."
        ),
        json_schema_extra={"unit": "1", "display_name": "To Bare Soil"},
        ge=0,
        le=1,
    )
    to_water: Optional[FlexibleRefValue(float)] = Field(
        None,
        description=(
            "Fraction redistributed to water surfaces within the grid (all six "
            "non-water surfaces; required when sfr > 0 when waterdist is given; "
            "water surfaces have no waterdist block)."
        ),
        json_schema_extra={"unit": "1", "display_name": "To Water"},
        ge=0,
        le=1,
    )
    to_runoff: Optional[FlexibleRefValue(float)] = Field(
        None,
        description=(
            "Fraction to surface runoff (impervious paved/bldgs; required when "
            "sfr > 0). Inapplicable on pervious surfaces: 0 normalises to "
            "absent at load; non-zero or post-load edits fail."
        ),
        json_schema_extra={"unit": "1", "display_name": "To Runoff"},
        ge=0,
        le=1,
    )  # For paved/bldgs
    to_soilstore: Optional[FlexibleRefValue(float)] = Field(
        None,
        description=(
            "Fraction to subsurface soil store (pervious evetr/dectr/grass/bsoil; "
            "required when sfr > 0). Inapplicable on paved/bldgs: 0 normalises "
            "to absent at load; non-zero or post-load edits fail."
        ),
        json_schema_extra={"unit": "1", "display_name": "To Soil Store"},
        ge=0,
        le=1,
    )  # For vegetated surfaces
    _surface_type: Optional[SurfaceType] = PrivateAttr(None)
    _authored_factory_fields: Optional[set[str]] = PrivateAttr(default=None)

    ref: Optional[Reference] = None

    @field_validator(
        "to_paved",
        "to_bldgs",
        "to_dectr",
        "to_evetr",
        "to_grass",
        "to_bsoil",
        "to_water",
        "to_runoff",
        "to_soilstore",
        mode="before",
    )
    @classmethod
    def _reject_bool_fraction(cls, v: object, info: ValidationInfo) -> object:
        """Reject booleans before Pydantic coerces False/True to 0.0/1.0."""
        if isinstance(v, RefValue):
            raw = v.value
        elif isinstance(v, dict) and "value" in v:
            raw = v["value"]
        else:
            raw = v
        if isinstance(raw, (bool, np.bool_)):
            raise ValueError(
                f"Invalid water distribution value for {info.field_name}: "
                f"expected a finite fraction in [0, 1], got {raw!r}"
            )
        return v

    def __init__(self, surface_type: Optional[SurfaceType] = None, **data):
        # Store surface type as private attribute
        super().__init__(**data)
        self._surface_type = surface_type

        # If surface type is provided, set default values
        if surface_type:
            self._set_defaults(surface_type)
            self.validate_distribution(
                surface_type, normalise_zero_disallowed=True
            )

    def _set_defaults(self, surface_type: SurfaceType):
        # Default distributions based on surface type
        default_distributions = {
            SurfaceType.PAVED: {
                "to_bldgs": RefValue(0.2),
                "to_evetr": RefValue(0.1),
                "to_dectr": RefValue(0.1),
                "to_grass": RefValue(0.1),
                "to_bsoil": RefValue(0.1),
                "to_water": RefValue(0.1),
                "to_runoff": RefValue(0.3),
            },
            SurfaceType.BLDGS: {
                "to_paved": RefValue(0.2),
                "to_evetr": RefValue(0.1),
                "to_dectr": RefValue(0.1),
                "to_grass": RefValue(0.1),
                "to_bsoil": RefValue(0.1),
                "to_water": RefValue(0.1),
                "to_runoff": RefValue(0.3),
            },
            SurfaceType.EVETR: {
                "to_paved": RefValue(0.1),
                "to_bldgs": RefValue(0.1),
                "to_dectr": RefValue(0.1),
                "to_grass": RefValue(0.1),
                "to_bsoil": RefValue(0.1),
                "to_water": RefValue(0.1),
                "to_soilstore": RefValue(0.4),
            },
            SurfaceType.DECTR: {
                "to_paved": RefValue(0.1),
                "to_bldgs": RefValue(0.1),
                "to_evetr": RefValue(0.1),
                "to_grass": RefValue(0.1),
                "to_bsoil": RefValue(0.1),
                "to_water": RefValue(0.1),
                "to_soilstore": RefValue(0.4),
            },
            SurfaceType.GRASS: {
                "to_paved": RefValue(0.1),
                "to_bldgs": RefValue(0.1),
                "to_dectr": RefValue(0.1),
                "to_evetr": RefValue(0.1),
                "to_bsoil": RefValue(0.1),
                "to_water": RefValue(0.1),
                "to_soilstore": RefValue(0.4),
            },
            SurfaceType.BSOIL: {
                "to_paved": RefValue(0.1),
                "to_bldgs": RefValue(0.1),
                "to_dectr": RefValue(0.1),
                "to_evetr": RefValue(0.1),
                "to_grass": RefValue(0.1),
                "to_water": RefValue(0.1),
                "to_soilstore": RefValue(0.4),
            },
        }

        if surface_type in default_distributions:
            defaults = default_distributions[surface_type]
            for key, value in defaults.items():
                if getattr(self, key) is None:
                    setattr(self, key, value)

    def _normalise_zero_disallowed(self, required_fields: set[str]) -> None:
        """Drop explicit numeric zeros from inapplicable destinations (load only).

        Omitted, ``None`` and ``{value: null}`` destinations stay absent; a
        zero (``0``, ``0.0``, ``-0.0`` or ``{value: 0.0}``) on a destination
        this surface does not own is normalised to absent (``None``). Any
        other value is left for :func:`check_water_distribution_values` to
        refuse.
        """
        from ..validation.rules.land_cover_kernels import (  # ruff: ignore[import-outside-top-level]
            is_normalisable_zero,
        )

        for field in type(self).model_fields:
            if not field.startswith("to_") or field in required_fields:
                continue
            value = getattr(self, field)
            raw = value.value if isinstance(value, RefValue) else value
            if raw is not None and is_normalisable_zero(raw):
                setattr(self, field, None)
                self.__pydantic_fields_set__.discard(field)

    def _destination_values(self) -> dict[str, object]:
        """Return every ``to_*`` destination unwrapped from ``RefValue``."""
        return {
            field: (value.value if isinstance(value, RefValue) else value)
            for field in type(self).model_fields
            if field.startswith("to_")
            for value in (getattr(self, field),)
        }

    def validate_distribution(
        self,
        surface_type: SurfaceType,
        *,
        require_complete: bool = True,
        normalise_zero_disallowed: bool = False,
    ) -> None:
        """Validate water distribution destinations and unit sum for a surface.

        The decision is made by the shared kernel
        :func:`~supy.data_model.validation.rules.land_cover_kernels.check_water_distribution_values`,
        which the ``water_distribution_routing`` catalogue rule also calls.

        Parameters
        ----------
        surface_type : SurfaceType
            Surface that owns this water distribution block.
        require_complete : bool, optional
            When True (active surface, ``sfr > 0``), every owning destination
            must be present and sum to ``1.0``. When False (inactive surface,
            ``sfr == 0``), owning destinations may be omitted or null while
            disallowed destinations and invalid supplied values remain rejected.
        normalise_zero_disallowed : bool, optional
            When True (YAML or model load), explicit numeric zeros in
            inapplicable destinations are normalised to absent (``None``). When
            False (default, used for post-load handoff checks), any non-null
            inapplicable destination including ``0.0`` raises ``ValueError``.
        """
        from ..validation.rules.land_cover_kernels import (  # ruff: ignore[import-outside-top-level]
            check_water_distribution_values,
        )

        if surface_type == SurfaceType.WATER:
            raise ValueError("Water surface should not have water distribution")
        if normalise_zero_disallowed:
            self._normalise_zero_disallowed(
                set(WATER_DISTRIBUTION_REQUIRED[surface_type.value])
            )
        error = check_water_distribution_values(
            surface_type.value,
            self._destination_values(),
            require_complete=require_complete,
        )
        if error is not None:
            raise ValueError(error)

    def _to_df_state_cols(self, grid_id: int, surf_idx: int) -> dict:
        list_waterdist_value = []
        for attr in (
            "to_paved",
            "to_bldgs",
            "to_evetr",
            "to_dectr",
            "to_grass",
            "to_bsoil",
            "to_water",
        ):
            value = getattr(self, attr)
            raw = value.value if isinstance(value, RefValue) else value
            list_waterdist_value.append(0.0 if raw is None else raw)

        to_soilstore = (
            self.to_soilstore.value
            if isinstance(self.to_soilstore, RefValue)
            else self.to_soilstore
        )
        to_runoff = (
            self.to_runoff.value
            if isinstance(self.to_runoff, RefValue)
            else self.to_runoff
        )
        to_soilstore_or_runoff = to_runoff if to_soilstore is None else to_soilstore
        list_waterdist_value.append(
            0.0 if to_soilstore_or_runoff is None else to_soilstore_or_runoff
        )

        return {
            ("waterdist", f"({i}, {surf_idx})"): float(value)
            for i, value in enumerate(list_waterdist_value)
            if value is not None
        }

    def to_df_state(self, grid_id: int, surf_idx: int) -> pd.DataFrame:
        """Convert water distribution parameters to DataFrame state format.

        Args:
            grid_id: Grid ID for the DataFrame index
            surf_idx: Surface index (0=paved, 1=bldgs, 2=evetr, 3=dectr, 4=grass, 5=bsoil, 6=water)

        Returns:
            pd.DataFrame: DataFrame containing water distribution parameters with MultiIndex columns
        """
        cols = self._to_df_state_cols(grid_id, surf_idx)
        columns = pd.MultiIndex.from_tuples(cols.keys(), names=["var", "ind_dim"])
        return pd.DataFrame(
            index=pd.Index([grid_id], name="grid"),
            columns=columns,
            data=[list(cols.values())],
            dtype=float,
        )

    @classmethod
    def from_df_state(
        cls, df: pd.DataFrame, grid_id: int, surf_idx: int
    ) -> "WaterDistribution":
        """
        Reconstruct WaterDistribution from a DataFrame state format.

        Args:
            df (pd.DataFrame): DataFrame containing water distribution parameters.
            grid_id (int): Grid ID for the DataFrame index.
            surf_idx (int): Surface index for identifying columns.

        Returns:
            WaterDistribution: Instance of WaterDistribution.
        """
        dict_surface_type = {
            0: SurfaceType.PAVED,
            1: SurfaceType.BLDGS,
            2: SurfaceType.EVETR,
            3: SurfaceType.DECTR,
            4: SurfaceType.GRASS,
            5: SurfaceType.BSOIL,
            6: SurfaceType.WATER,
        }
        surface_type = dict_surface_type[surf_idx]
        # initialize an instance of this class
        instance = cls(surface_type=surface_type)

        # Define the parameter names and their indices
        param_map = {
            "to_paved": 0,
            "to_bldgs": 1,
            "to_evetr": 2,
            "to_dectr": 3,
            "to_grass": 4,
            "to_bsoil": 5,
            "to_water": 6,
            # "to_soilstore": 7,
            # "to_runoff": 8,
        }

        # Extract the values from the DataFrame
        params = {
            param: df.loc[grid_id, ("waterdist", f"({idx}, {surf_idx})")]
            for param, idx in param_map.items()
        }
        for param, value in params.items():
            value = RefValue(value)
            if getattr(instance, param) is not None:
                setattr(instance, param, value)

        # set the last to_soilstore or to_runoff
        waterdist_last = df.loc[grid_id, ("waterdist", f"(7, {surf_idx})")]
        waterdist_last = RefValue(waterdist_last)
        if getattr(instance, "to_soilstore") is None:
            setattr(instance, "to_runoff", waterdist_last)
        else:
            setattr(instance, "to_soilstore", waterdist_last)

        return instance


DRAINAGE_COEFFICIENT_REQUIREMENT = (
    ". Required and finite on active non-water surfaces using equations "
    "1, 2 or 3. Explicit zero is allowed."
)


# The buildings and water differ; see BldgsProperties and WaterProperties.
_DRAINAGE = drainage_entries()


class StorageDrainParams(DataModelBase):
    """Parameters for surface water storage drainage."""

    model_config = ConfigDict(title="Drainage Parameters")

    store_min: FlexibleRefValue(float) = Field(
        ge=0,
        default=0.0,
        description=(
            "Minimum storage capacity, kept for compatibility with the legacy "
            "tables. The model does not read it."
        ),
        json_schema_extra={
            "unit": "kg m-2",
            "display_name": "Minimum Storage",
            "provides_to": nothing("only the legacy tables had a use for it"),
        },
    )
    store_max: Optional[FlexibleRefValue(float)] = Field(
        ge=0,
        default=None,
        description=(
            "Interception storage capacity of the surface: the depth of water "
            "the surface can hold. It is the default for store_cap. The model "
            "does not read this value directly."
        ),
        json_schema_extra={
            "unit": "kg m-2",
            "display_name": "Maximum Storage",
            # It stands in for a capacity that is not given.
            "provides_to": _DRAINAGE["store_max"],
        },
    )
    store_cap: Optional[FlexibleRefValue(float)] = Field(
        ge=0,
        default=None,
        description=(
            "Storage capacity the model uses as the surface's current capacity: "
            "the drainage threshold when drain_eq is 1, and the capacity used "
            "by the Rutter evaporation option and the moisture terms that read "
            "it. Defaults to store_max when not given. For deciduous trees the "
            "model updates it daily with leaf state. "
            "For paved surfaces, this might represent depression "
            "storage; for vegetated surfaces, it includes canopy interception "
            "storage. See the SUEWS SiteInfo typical values page for examples of "
            "storage-capacity values: "
            "https://docs.suews.io/latest/inputs/tables/SUEWS_SiteInfo/Typical_Values.html."
        ),
        json_schema_extra={
            "unit": "kg m-2",
            "display_name": "Storage Capacity",
            "provides_to": _DRAINAGE["store_cap"],
        },
    )
    drain_eq: FlexibleRefValue(int) = Field(
        default=0,
        description=(
            "Drainage equation selection (1: threshold power law; 2: modified "
            "Rutter exponential equation; 3: power law). The default 0 is an "
            "unset placeholder and should be replaced for configured surfaces"
        ),
        json_schema_extra={
            "unit": None,
            "display_name": "Drainage Equation",
            "provides_to": _DRAINAGE["drain_eq"],
        },
    )
    drain_coef_1: Optional[FlexibleRefValue(float)] = Field(
        default=None,
        description=(
            "Drainage coefficient 1; interpretation and units depend on drain_eq"
            + DRAINAGE_COEFFICIENT_REQUIREMENT
        ),
        json_schema_extra={
            **conditional_unit_extra(
                ConditionalUnitSpec(
                    selector="drain_eq",
                    selector_scope="sibling",
                    selector_model="StorageDrainParams",
                    selector_field="drain_eq",
                    cases={
                        "1": ConditionalUnitCase(
                            label="Threshold power law",
                            kind="formula",
                            expression="(kg m-2)^(1 - drain_coef_2) h-1",
                            base_units=("kg m-2", "h"),
                            depends_on=("drain_coef_2",),
                            formula=(
                                "drain = drain_coef_1 * "
                                "(state - store_cap)**drain_coef_2 / nsh_real "
                                "for state >= store_cap, else 0"
                            ),
                            note=(
                                "No fixed CF unit: the storage-unit exponent depends on "
                                "the fitted dimensionless exponent drain_coef_2 "
                                "(1 kg m-2 = 1 mm liquid water; "
                                "nsh_real = 3600 / tstep is timesteps per hour)."
                            ),
                        ),
                        "2": ConditionalUnitCase(
                            label="Modified Rutter exponential",
                            kind="cf",
                            unit="kg m-2 h-1",
                            formula=(
                                "drain = drain_coef_1 * "
                                "(exp(drain_coef_2 * state) - 1) / nsh_real"
                            ),
                            note=(
                                "Hourly drainage flux scale (numerically equal to "
                                "mm h-1 for liquid water; nsh_real = 3600 / tstep "
                                "is timesteps per hour)."
                            ),
                        ),
                        "3": ConditionalUnitCase(
                            label="Power law without threshold",
                            kind="formula",
                            expression="(kg m-2)^(1 - drain_coef_2) h-1",
                            base_units=("kg m-2", "h"),
                            depends_on=("drain_coef_2",),
                            formula=(
                                "drain = drain_coef_1 * state**drain_coef_2 / nsh_real"
                            ),
                            note=(
                                "No fixed CF unit: the storage-unit exponent depends on "
                                "the fitted dimensionless exponent drain_coef_2 "
                                "(1 kg m-2 = 1 mm liquid water; "
                                "nsh_real = 3600 / tstep is timesteps per hour)."
                            ),
                        ),
                    },
                    activation_note=(
                        "Applied to non-water surfaces with positive surface fraction "
                        "(sfr > 0); ignored for water and inactive surfaces."
                    ),
                    inactive_note=(
                        "drain_eq = 0 is an unset placeholder and any code outside "
                        "{1, 2, 3} (including retired equation 4) selects no drainage "
                        "branch in Fortran."
                    ),
                )
            ),
            "display_name": "Drainage Coefficient 1",
            "provides_to": _DRAINAGE["drain_coef_1"],
        },
    )
    drain_coef_2: Optional[FlexibleRefValue(float)] = Field(
        default=None,
        description=(
            "Drainage coefficient 2; interpretation and units depend on drain_eq"
            + DRAINAGE_COEFFICIENT_REQUIREMENT
        ),
        json_schema_extra={
            **conditional_unit_extra(
                ConditionalUnitSpec(
                    selector="drain_eq",
                    selector_scope="sibling",
                    selector_model="StorageDrainParams",
                    selector_field="drain_eq",
                    cases={
                        "1": ConditionalUnitCase(
                            label="Threshold power law",
                            kind="cf",
                            unit="1",
                            formula=(
                                "drain = drain_coef_1 * "
                                "(state - store_cap)**drain_coef_2 / nsh_real "
                                "for state >= store_cap, else 0"
                            ),
                            note="Dimensionless power-law exponent.",
                        ),
                        "2": ConditionalUnitCase(
                            label="Modified Rutter exponential",
                            kind="cf",
                            unit="m2 kg-1",
                            formula=(
                                "drain = drain_coef_1 * "
                                "(exp(drain_coef_2 * state) - 1) / nsh_real"
                            ),
                            note=(
                                "Inverse surface-water storage scale multiplying "
                                "state in kg m-2 (numerically equal to mm-1 for "
                                "liquid water)."
                            ),
                        ),
                        "3": ConditionalUnitCase(
                            label="Power law without threshold",
                            kind="cf",
                            unit="1",
                            formula=(
                                "drain = drain_coef_1 * state**drain_coef_2 / nsh_real"
                            ),
                            note="Dimensionless power-law exponent.",
                        ),
                    },
                    activation_note=(
                        "Applied to non-water surfaces with positive surface fraction "
                        "(sfr > 0); ignored for water and inactive surfaces."
                    ),
                    inactive_note=(
                        "drain_eq = 0 is an unset placeholder and any code outside "
                        "{1, 2, 3} (including retired equation 4) selects no drainage "
                        "branch in Fortran."
                    ),
                )
            ),
            "display_name": "Drainage Coefficient 2",
            "provides_to": _DRAINAGE["drain_coef_2"],
        },
    )

    ref: Optional[Reference] = None

    def is_placeholder(self) -> bool:
        """Return whether the block provides no physical input beyond factory defaults."""
        for name, field in type(self).model_fields.items():
            if name == "ref":
                continue
            value = getattr(self, name)
            if isinstance(value, RefValue):
                value = value.value
            if value is not None and (
                name in self.model_fields_set or value != field.default
            ):
                return False
        return True

    def _current_store_cap(self):
        """Resolve the capacity from the current inputs without changing them."""
        capacity = self.store_cap
        if (capacity.value if isinstance(capacity, RefValue) else capacity) is None:
            maximum = self.store_max
            value = maximum.value if isinstance(maximum, RefValue) else maximum
            if value is not None:
                return RefValue(value)
        return capacity

    @model_serializer(mode="wrap")
    def _dump_storage(self, handler, info):
        if not isinstance(self, StorageDrainParams):
            # Pydantic hands over whatever was assigned to the field, null too.
            # The check of the field refuses it, once it has been written out.
            return handler(self)
        if self.is_placeholder():
            # Preserve supplied metadata and nulls without emitting factory values.
            supplied = {
                k: v for k, v in handler(self).items() if k in self.model_fields_set
            }
            if info.round_trip:
                # Dropping the value key leaves a wrapped null unreadable as a RefValue.
                for name, leaf in supplied.items():
                    if name != "ref" and isinstance(leaf, dict):
                        leaf.setdefault("value", None)
            return supplied
        # Saved YAML and partial updates must preserve the original input.
        # A resolved engine dump needs the capacity even when it was omitted.
        if info.round_trip or info.exclude_unset:
            return handler(self)
        capacity = self._current_store_cap()
        if capacity is self.store_cap:
            return handler(self)
        return handler(self.model_copy(update={"store_cap": capacity}))

    def _to_df_state_cols(self, grid_id: int, surf_idx: int) -> dict:
        field_names = [
            "store_min",
            "drain_eq",
            "drain_coef_1",
            "drain_coef_2",
            "store_max",
            "store_cap",
        ]

        drain_col = bridge_columns("SurfaceProperties").get(
            "storage_drain_params", "storage_drain_params"
        )
        # An all-missing block is a partial-configuration marker, not an
        # implicit equation/zero coefficient. Retain it across DF round-trips.
        if self.is_placeholder():
            return {
                (drain_col, f"({i}, {surf_idx})"): float("nan")
                for i in range(len(field_names))
            }
        cols = {}
        for i, var in enumerate(field_names):
            field_val = (
                self._current_store_cap() if var == "store_cap" else getattr(self, var)
            )
            if field_val is not None:
                val = field_val.value if isinstance(field_val, RefValue) else field_val
            else:
                # Missing coefficients must not become executable zeros.
                val = float("nan") if var in ("drain_coef_1", "drain_coef_2") else 0.0
            cols[(drain_col, f"({i}, {surf_idx})")] = (
                float("nan") if val is None else float(val)
            )
        return cols

    def to_df_state(self, grid_id: int, surf_idx: int) -> pd.DataFrame:
        """Convert storage and drain parameters to DataFrame state format.

        Args:
            grid_id: Grid ID for the DataFrame index
            surf_idx: Surface index (0=paved, 1=bldgs, 2=dectr, 3=evetr, 4=grass, 5=bsoil, 6=water)

        Returns:
            pd.DataFrame: DataFrame containing storage and drain parameters with MultiIndex columns
        """
        cols = self._to_df_state_cols(grid_id, surf_idx)
        columns = pd.MultiIndex.from_tuples(cols.keys(), names=["var", "ind_dim"])
        return pd.DataFrame(
            index=pd.Index([grid_id], name="grid"),
            columns=columns,
            data=[list(cols.values())],
            dtype=float,
        )

    @classmethod
    def from_df_state(
        cls, df: pd.DataFrame, grid_id: int, surf_idx: int
    ) -> "StorageDrainParams":
        """
        Reconstruct StorageDrainParams from DataFrame state format.

        Args:
            df: DataFrame containing storage and drain parameters.
            grid_id: Grid ID for the DataFrame index.
            surf_idx: Surface index (0=paved, 1=bldgs, 2=dectr, 3=evetr, 4=grass, 5=bsoil, 6=water).

        Returns:
            StorageDrainParams: Instance of StorageDrainParams.
        """
        # Define the parameter names and their indices
        param_map = {
            "store_min": 0,
            "drain_eq": 1,
            "drain_coef_1": 2,
            "drain_coef_2": 3,
            "store_max": 4,
            "store_cap": 5,
        }

        drain_col = bridge_columns("SurfaceProperties").get(
            "storage_drain_params", "storage_drain_params"
        )
        # Extract the values from the DataFrame
        params = {
            param: df.loc[grid_id, (drain_col, f"({idx}, {surf_idx})")]
            for param, idx in param_map.items()
        }

        if all(pd.isna(value) for value in params.values()):
            return cls()
        # Missing coefficients stay absent; declared finite zeros stay values.
        params = {
            key: None if key in ("drain_coef_1", "drain_coef_2") and pd.isna(value)
            else RefValue(value)
            for key, value in params.items()
        }

        # Create an instance using the extracted parameters
        return cls(**params)
