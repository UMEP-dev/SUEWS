from typing import ClassVar, Optional
import pandas as pd
from pydantic import ConfigDict, Field
from .type import DataModelBase, RefValue, Reference, FlexibleRefValue, df_from_cols


class OHMCoefficients(DataModelBase):
    """Objective Hysteresis Model coefficients."""

    model_config = ConfigDict(title="OHM Coefficients")

    a1: Optional[FlexibleRefValue(float)] = Field(
        description="OHM coefficient a1: dimensionless coefficient relating storage heat flux to net radiation",
        json_schema_extra={
            "unit": "1",
            "display_name": "OHM Coefficient a1",
        },
        default=None,
    )
    a2: Optional[FlexibleRefValue(float)] = Field(
        description="OHM coefficient a2: time coefficient relating storage heat flux to rate of change of net radiation",
        json_schema_extra={"unit": "h", "display_name": "OHM Coefficient a2"},
        default=None,
    )
    a3: Optional[FlexibleRefValue(float)] = Field(
        description="OHM coefficient a3: constant offset term for storage heat flux",
        json_schema_extra={"unit": "W m-2", "display_name": "OHM Coefficient a3"},
        default=None,
    )

    ref: Optional[Reference] = None

    def _to_df_state_cols(self, grid_id: int, surf_idx: int, idx_s) -> dict:
        a_map = {
            "a1": 0,
            "a2": 1,
            "a3": 2,
        }
        cols = {("gridiv", "0"): grid_id}
        for aX, idx_a in a_map.items():
            str_idx = f"({surf_idx}, {idx_s}, {idx_a})"
            field_val = getattr(self, aX)
            val = field_val.value if isinstance(field_val, RefValue) else field_val
            # A coefficient that was left out stays missing: as 0 it would pass
            # for a real value once the surface is given an area.
            cols[("ohm_coef", str_idx)] = float("nan") if val is None else val
        return cols

    def to_df_state(self, grid_id: int, surf_idx: int, idx_s) -> pd.DataFrame:
        """Convert OHM coefficients to DataFrame state format.

        Args:
            grid_id (int): Grid ID
            surf_idx (int): Surface index

        Returns:
            pd.DataFrame: DataFrame containing OHM coefficients with MultiIndex columns
        """
        return df_from_cols(
            self._to_df_state_cols(grid_id, surf_idx, idx_s),
            index=pd.Index([grid_id], name="grid"),
        )

    @classmethod
    def from_df_state(
        cls, df: pd.DataFrame, grid_id: int, surf_idx: int, idx_s: int
    ) -> "OHMCoefficients":
        """
        Reconstruct OHMCoefficients from DataFrame state format.

        Args:
            df (pd.DataFrame): DataFrame containing OHM coefficients.
            grid_id (int): Grid ID.
            surf_idx (int): Surface index.

        Returns:
            OHMCoefficients: Reconstructed instance.
        """
        # Map coefficient to indices
        a_map = {"a1": 0, "a2": 1, "a3": 2}

        # Extract values for each season/wetness combination
        params = {
            aX: df.loc[grid_id, ("ohm_coef", f"({surf_idx}, {idx_s}, {idx})")]
            for aX, idx in a_map.items()
        }

        # Convert to RefValue; NaN marks a coefficient that was left out
        params = {
            key: None if pd.isna(value) else RefValue(value)
            for key, value in params.items()
        }

        return cls(**params)


class OHM_Coefficient_season_wetness(DataModelBase):
    """OHM coefficients for different seasonal and wetness conditions."""

    model_config = ConfigDict(title="Seasonal/Wetness OHM Coefficients")

    summer_dry: OHMCoefficients = Field(
        description="OHM coefficient for summer dry conditions",
        default_factory=OHMCoefficients,
        json_schema_extra={"display_name": "Summer Dry Coefficients"},
    )
    summer_wet: OHMCoefficients = Field(
        description="OHM coefficient for summer wet conditions",
        default_factory=OHMCoefficients,
        json_schema_extra={"display_name": "Summer Wet Coefficients"},
    )
    winter_dry: OHMCoefficients = Field(
        description="OHM coefficient for winter dry conditions",
        default_factory=OHMCoefficients,
        json_schema_extra={"display_name": "Winter Dry Coefficients"},
    )
    winter_wet: OHMCoefficients = Field(
        description="OHM coefficient for winter wet conditions",
        default_factory=OHMCoefficients,
        json_schema_extra={"display_name": "Winter Wet Coefficients"},
    )

    ref: Optional[Reference] = None

    def _to_df_state_cols(self, grid_id: int, surf_idx: int) -> dict:
        cols = {("gridiv", "0"): grid_id}
        for idx_s, coef in enumerate([
            self.summer_wet,
            self.summer_dry,
            self.winter_wet,
            self.winter_dry,
        ]):
            for k, v in coef._to_df_state_cols(grid_id, surf_idx, idx_s).items():
                cols.setdefault(k, v)
        return cols

    def to_df_state(self, grid_id: int, surf_idx: int) -> pd.DataFrame:
        """Convert OHM coefficients to DataFrame state format.

        Args:
            grid_id (int): Grid ID
            surf_idx (int): Surface index
            idx_a (int): Index for coefficient (0=a1, 1=a2, 2=a3)

        Returns:
            pd.DataFrame: DataFrame containing OHM coefficients with MultiIndex columns
        """
        return df_from_cols(
            self._to_df_state_cols(grid_id, surf_idx),
            index=pd.Index([grid_id], name="grid"),
        )

    @classmethod
    def from_df_state(
        cls, df: pd.DataFrame, grid_id: int, surf_idx: int
    ) -> "OHM_Coefficient_season_wetness":
        """
        Reconstruct OHM_Coefficient_season_wetness from DataFrame state format.

        Args:
            df (pd.DataFrame): DataFrame containing OHM coefficients.
            grid_id (int): Grid ID.
            surf_idx (int): Surface index.
            idx_a (int): Index for coefficient (0=a1, 1=a2, 2=a3).

        Returns:
            OHM_Coefficient_season_wetness: Reconstructed instance.
        """

        summer_dry = OHMCoefficients.from_df_state(df, grid_id, surf_idx, 1)
        summer_wet = OHMCoefficients.from_df_state(df, grid_id, surf_idx, 0)
        winter_dry = OHMCoefficients.from_df_state(df, grid_id, surf_idx, 3)
        winter_wet = OHMCoefficients.from_df_state(df, grid_id, surf_idx, 2)

        return cls(
            summer_dry=summer_dry,
            summer_wet=summer_wet,
            winter_dry=winter_dry,
            winter_wet=winter_wet,
        )


class SnowOHMCoefficients(DataModelBase):
    """OHM coefficients of snow, which always stores heat as in a wet winter."""

    model_config = ConfigDict(title="Snow OHM Coefficients")

    #: Index of ``winter_wet`` among the four sets of the state table.
    _DF_STATE_WINTER_WET: ClassVar[int] = 2
    #: What the state table holds in the other three sets of snow's row. No
    #: calculation reads them and they are not read back.
    _DF_STATE_UNUSED_SET: ClassVar[tuple[float, ...]] = (0.25, 0.6, -30.0)

    winter_wet: OHMCoefficients = Field(
        description="OHM coefficients that the model uses for snow in every season",
        default_factory=OHMCoefficients,
        json_schema_extra={"display_name": "Winter Wet Coefficients"},
    )

    ref: Optional[Reference] = None

    def _to_df_state_cols(self, grid_id: int, surf_idx: int) -> dict:
        cols = self.winter_wet._to_df_state_cols(
            grid_id, surf_idx, self._DF_STATE_WINTER_WET
        )
        for idx_s in {0, 1, 2, 3} - {self._DF_STATE_WINTER_WET}:
            for idx_a, value in enumerate(self._DF_STATE_UNUSED_SET):
                cols["ohm_coef", f"({surf_idx}, {idx_s}, {idx_a})"] = value
        return cols

    @classmethod
    def from_df_state(
        cls, df: pd.DataFrame, grid_id: int, surf_idx: int
    ) -> "SnowOHMCoefficients":
        """Reconstruct the coefficients of snow from DataFrame state format."""
        return cls(
            winter_wet=OHMCoefficients.from_df_state(
                df, grid_id, surf_idx, cls._DF_STATE_WINTER_WET
            )
        )
