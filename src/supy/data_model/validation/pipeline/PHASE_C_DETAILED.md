# Phase C: Configuration Consistency Check Guide

## Overview

Phase C performs comprehensive configuration consistency checks to ensure configuration compatibility with selected physics options and model capabilities. This detailed guide covers the validation implementation specific to SUEWS using the Pydantic framework.

## Table of Contents

- [Architecture and Design](#architecture-and-design)
- [Technical Implementation](#technical-implementation)
- [SUEWS-Specific Model Validators](#suews-specific-model-validators)
- [Conditional Validation Logic](#conditional-validation-logic)
- [SUEWS-Specific Field Validators](#suews-specific-field-validators)
- [Phase C Error Handling and Reporting](#phase-c-error-handling-and-reporting)
- [Processing Modes and Behaviour](#processing-modes-and-behaviour)
- [Integration with SUEWS Configuration System](#integration-with-suews-configuration-system)
- [Output Files Structure](#output-files-structure)
- [Troubleshooting](#troubleshooting)
- [Technical Details and Implementation Notes](#technical-details-and-implementation-notes)

## Architecture and Design

Phase C implements the same comprehensive Pydantic validation system used by `SUEWSConfig.from_yaml()` when loading YAML configurations in SUEWS. Unlike standard Pydantic documentation, this focuses on the **actual model validators and custom validation rules** implemented in the SUEWS data model.

**Core Design Principle:**
- Uses Pydantic v2 with `@model_validator` and `@field_validator` decorators
- Centralised validation in `SUEWSConfig` class for cross-site validation
- Conditional validation based on physics options and land cover configurations

## Technical Implementation

### Core Files and Structure

- `core.py`: Main SUEWSConfig class with all model validators
- `phase_c_reports.py`: Specialised report generation for Pydantic validation errors
- `model.py`, `site.py`, `surface.py`, `state.py`, `profile.py`: Individual field validators for specific data types
- Integration with `suews_yaml_processor.py` for Phase C execution

### Key Pydantic Components

```python
from pydantic import (
    BaseModel, Field, model_validator, field_validator,
    ValidationError, ConfigDict
)

class SUEWSConfig(BaseModel):
    model_config = ConfigDict(
        validate_assignment=True,
        extra="forbid",  # Reject extra fields not in schema
        arbitrary_types_allowed=True
    )
```

## SUEWS-Specific Model Validators

Phase C implements **specialised model validators** in the SUEWSConfig class.

### 1. Parameter Completeness Validation

```python
@model_validator(mode="after")
def validate_parameter_completeness(self) -> "SUEWSConfig":
    """Validate all parameters after full construction."""
```

**Function**: Cross-site validation summary with issue tracking  
**Validates**: Completeness of all required parameters across all sites  
**Output**: Populates `_validation_summary` for internal tracking

### 2. Model Output Configuration

```python
@model_validator(mode="after")
def validate_parameter_completeness(self) -> "SUEWSConfig":
    """Asks the catalogue rules output_frequency_timestep and output_daylight_timezone."""
```

**Function**: Output frequency and output clock  
**Validates**:
- Output frequency must be positive
- Frequency must be multiple of simulation timestep
- A daylight-saving output clock needs both `startdls` and `enddls`

### 3. Radiation Method Compatibility

```python
@model_validator(mode="after")
def validate_model_radiation_method(self) -> "SUEWSConfig":
    """Validate radiation method configuration compatibility with forcing file."""
```

**Function**: Physics option compatibility with available data  
**Validates**:
- `netradiationmethod` compatibility with forcing file availability
- Sample data file detection for method-specific requirements
- Cross-validation between physics selection and data availability

### 4. Site Required Fields Validation

```python
@model_validator(mode="after")
def validate_site_required_fields(self) -> "SUEWSConfig":
    """Validate that all sites have required fields with valid values."""
```

**Function**: Critical site properties validation  
**Validates**:
- Required fields: `lat`, `lng`, `alt`, `timezone`, `surfacearea`, `z`, `z0m_in`, `zdm_in`
- RefValue wrapper validation (ensures `value` attribute is not null)
- Physical constraints: `z0m_in < zdm_in`

### 5. Snow Parameters Validation

```python
@model_validator(mode="after")
def validate_snow_parameters(self) -> "SUEWSConfig":
    """Validate snow parameters for all sites in the configuration."""
```

**Function**: Snow model parameter consistency  
**Validates**:
- `crwmin < crwmax`
- `snowalbmin < snowalbmax`
- Applied to all sites with snow parameters defined

### 6. Albedo Range Validation

```python
@model_validator(mode="after")
def validate_albedo_ranges(self) -> "SUEWSConfig":
    """Validate albedo ranges for vegetated surfaces in all sites."""
```

**Function**: Vegetation albedo parameter consistency  
**Validates**:
- `alb_min <= alb_max` for vegetated surfaces (evetr, dectr, grass)
- Applied per surface type across all sites
- Ensures valid albedo parameter ranges for vegetation modelling

### 7. Deciduous Porosity Validation

```python
@model_validator(mode="after")
def validate_deciduous_porosity_ranges(self) -> "SUEWSConfig":
    """Validate porosity ranges for deciduous trees in all sites."""
```

**Function**: Deciduous tree porosity parameter validation  
**Validates**:
- `pormin_dec < pormax_dec` (minimum < maximum porosity)
- Applied to deciduous tree properties across all sites

### 8. Site, Scheme and Layer Inputs

`validate_site_required_fields` and `validate_scheme_gated_parameters` pass the current values to the rules in `SITE_RULES` and `SCHEME_INPUT_RULES` (`validation/model_judge.py`) and refuse what these refuse: a required site field that is missing, a value that a chosen scheme cannot use, and roof, wall and layer arrays that do not match `nlayer`. `suews validate` runs the same rules, so the conditions are stated only there. `validate_scheme_gated_parameters` then stores each accepted value in the form its field uses.

### 9. Surface States Validation

```python
@model_validator(mode="after")
def validate_surface_states(self) -> "SUEWSConfig":
    """Validate surface state types match expected surface types across all sites."""
```

**Function**: Initial state surface type consistency  
**Validates**:
- `InitialStateVeg`: DECTR, EVETR, or GRASS only
- `InitialStateDectr`: DECTR only
- Surface-specific initial state classes have correct surface types

### 10. Legacy HDD Format Conversion

The root-level `convert_legacy_hdd_formats` validator was removed with the strict loader (#2690); `HDD_ID` itself converts the twelve-value list form, so the behaviour below is unchanged.

**Function**: Backward compatibility for HDD_ID data  
**Validates**: Converts legacy list formats to dictionary format  
**Mode**: `before` - preprocesses data before validation

### 11. Surface Types Validation

```python
@model_validator(mode="after")
def set_surface_types_validation(self) -> "SUEWSConfig":
    """Set surface types on all land cover properties across all sites."""
```

**Function**: Surface type identifier assignment  
**Validates**: Ensures all surface properties have correct surface type identifiers  
**Required**: For internal validation and processing logic

### 12. Hourly Profile Validation

```python
@model_validator(mode="after")
def validate_hourly_profile_hours(self) -> "SUEWSConfig":
    """Validate hourly profiles have complete and valid hour coverage."""
```

**Function**: Hourly profile completeness validation  
**Validates**:
- Any hourly profile defined must have complete 24-hour coverage (hours 1-24)
- Applied to all profile types across all sites

### Supporting Validation Functions

Phase C includes specialised helper functions used by the main model validators:

#### Thermal Layers Validation

```python
def _check_thermal_layers(self, thermal_layers, surface_type: str, site_name: str) -> bool:
    """Check thermal layer parameters with _is_valid_layer_array() helper."""
```

- **Function**: When thermal_layers explicitly provided, `dz`, `k`, `rho_cp` arrays must be non-empty and numeric
- **Special Case**: Detects `cp` vs `rho_cp` naming errors with `_check_thermal_layers_naming_issue()`
- **Helper Function**: `_is_valid_layer_array()` validates RefValue wrappers and plain arrays

#### Land Cover Surface Validation

```python
def _collect_land_cover_issues(self, land_cover, site_name: str, site_index: int, annotator) -> None:
    """Collect land cover validation issues."""
```

- **Functions**: `_collect_land_cover_issues()`
- **Logic**: When surface fraction `> 0`, validates surface-specific parameters and fraction totals
- **Building-specific**: `bldgs.sfr > 0.05` requires `bldgh`, `faibldg`

## Conditional Validation Logic

Phase C implements **conditional validation systems** that apply based on physics options and configuration content.

> **Important Behavior Change**: Conditional validation is now **disabled by default** unless physics parameters are explicitly configured by the user. This prevents unexpected validation failures from default physics values (e.g., `rslmethod` defaults to 2, which would otherwise trigger RSL validation). Conditional validation only applies when users explicitly set physics methods that require additional parameters.

### 1. Schemes That Need Each Other, or Inputs Together

```python
def _collect_conditional_findings(self, *, at_handoff: bool = False) -> list[RuleFinding]:
    """Return what the catalogue refuses about the schemes chosen together."""
```

- **Logic**: Passes the current values to the rules in `SCHEME_RULES` (`validation/model_judge.py`) and returns what they refuse. `suews validate` runs the same rules, so the conditions are stated only there:
  - `option_dependencies`: schemes that cannot be combined.
  - `rsl_building_frontal_area`: `bldgs.faibldg` under the variable roughness sublayer method, where the user chose that method.
  - `dyohm_storage_inputs`: building material layers and `lambda_c` under DyOHM storage heat.
  - `spartacus_geometry`: layer boundaries, fractions, scales, and building and tree heights under SPARTACUS radiation.

### 2. STEBBS Method Validation

```python
def _stebbs_findings(self) -> list[RuleFinding]:
    """Return what the catalogue refuses in the STEBBS inputs a scheme reads."""
```

- **Logic**: When STEBBS is on, or an EHC scheme reads the STEBBS indoor air temperature, passes the current values to the rules in `STEBBS_MODEL_RULES` (`validation/catalogue/stebbs_rules.py`) and returns what they refuse. `suews validate` runs the same rules, so the conditions are stated only there.

### Orchestration Pattern

`_collect_conditional_findings()` asks the STEBBS rules and the rules in `SCHEME_RULES` once for the whole configuration and returns all their findings together. `_validate_conditional_parameters()` returns the messages of those findings.

## SUEWS-Specific Field Validators

### Temperature Field Validation

```python
@field_validator("temperature", mode="before")
def validate_temperature(cls, v):
    """Handle temperature arrays and RefValue wrappers."""
```

**Location**: `state.py`  
**Function**: Temperature array validation for thermal layers  
**Validates**: Proper temperature value extraction from RefValue wrappers

### Output Groups Validation

```python
@field_validator("groups")
def validate_groups(cls, v):
    """Validate output group selections."""
```

**Location**: `model.py`  
**Function**: Output group validation  
**Validates**: Valid groups: `{"SUEWS", "DailyState", "snow", "ESTM", "RSL", "BL", "debug"}`

### Numeric Type Conversion

```python
@field_validator("tstep", "diagnose", mode="after")
def validate_int_float(cls, v):
    """Convert numpy types to native Python types."""
```

**Location**: `model.py`  
**Function**: NumPy type normalisation  
**Validates**: Converts numpy int/float types to native Python types

### Profile Data Validation

```python
@field_validator("working_day", "holiday", mode="before")
def convert_keys_to_str(cls, v: Dict) -> Dict[str, float]:
    """Convert hourly profile keys to strings."""
```

**Location**: `profile.py`
**Function**: Hourly profile key standardisation
**Validates**: Ensures consistent string keys for 24-hour profiles

### Daylight Saving Time Parameters

**Field Constraints** (`human_activity.py`): DOY range [1, 366], allows None

**Catalogue rules** (`geographic` and `dls_schedule_mismatch`, asked by `config.py:validate_parameter_completeness`): Multi-level validation with error and informational reporting

**Validation Layers**:

1. **Basic Range** (field-level): `ge=1, le=366` - catches invalid values (negative, zero, >366, placeholders)
2. **Consistency** (cross-model): Both set or both None - **ERROR** if only one parameter set
3. **Leap Year** (cross-model): DOY 366 only valid in leap years - **ERROR** if DOY 366 in non-leap year
4. **Location-Based Comparison** (cross-model): Compares user values with calculated DLS - **INFO** in report "NO ACTION NEEDED" section
   - Calculates precise DLS transitions using site coordinates (`DLSCheck` class from `yaml_helpers.py`)
   - Provides parameter-specific recommendations with actual calculated values (e.g., "startdls for site KCL: DLS values differ from calculated values based on your location (lat=51.51, lng=-0.12). Check your value (15) against the calculated one (91). You might need to change your startdls.")
   - Separate messages generated for startdls and enddls when values differ

**Note**: Phase B automatically calculates/corrects DLS values using timezone data (whether None or incorrect)

### Timezone Validation

```python
@model_validator(mode="before")
@classmethod
def validate_timezone(cls, values):
    """Convert numeric timezone values to TimezoneOffset enum."""
```

**Location**: `site.py`  
**Function**: Timezone format standardisation  
**Validates**: Converts numeric timezone values to proper enum format

## Phase C Error Handling and Reporting

### Pydantic Error Processing

`validate_phase_c()` in `consistency_checks.py` turns each Pydantic error into one issue with a problem code and the path the user wrote.

### Report Structure

```text
# SUEWS Validation Report
# ==================================================
# Mode: Public
# ==================================================

## ACTION NEEDED
- Found (1) critical Pydantic validation error(s):
-- netradiationmethod: Field required [type=missing, input_value=None] For further information visit https://errors.pydantic.dev/2.11/v/missing
   Location: model.physics.netradiationmethod
```

### Error Information Extraction

- **Field Path**: `".".join(str(loc) for loc in error.get("loc", []))`
- **Error Type**: `error.get("type", "unknown")`
- **Input Value**: `error.get("input", "")`
- **Pydantic URL**: `error.get("url")` for detailed documentation

### Report Consolidation

Phase C reports include information from previous phases (A/B) when available:

- **Phase A Information**: Missing parameters, extra parameters
- **Phase B Information**: Scientific warnings, automatic adjustments
- **Phase C Information**: Pydantic validation errors, conditional validation details

## Processing Modes and Behaviour

### Mode-Independent Validation

Phase C validation is **identical** in both public and developer modes. The mode parameter only affects report formatting.

### Actual Mode Behaviour

- **Public Mode**: Standard Pydantic validation with user-friendly error reporting
- **Developer Mode**: Identical validation with different report header
- **No Functional Difference**: Same validation rules, same error detection

### Input Source Behaviour

- **Standalone C**: Always validates original user YAML directly
- **AC/BC/ABC workflows**: Uses output from previous phase (A or B)

### Output Generation Behaviour

- **Success**: Produces `updated_<filename>.yml` with Pydantic-compliant configuration
- **Failure**: No updated YAML generated, comprehensive error report produced as `report_<filename>.txt`

## Integration with SUEWS Configuration System

### Direct Integration

Phase C uses the **same validation system** that `SUEWSConfig.from_yaml()` uses internally:

```python
# Phase C validation is equivalent to:
try:
    config = SUEWSConfig.from_yaml(yaml_file)
    # If this succeeds, Phase C validation passes
except ValidationError as e:
    # Phase C reports this error through phase_c_reports.py
```

### Validation Coverage

- **Identical Rules**: Same validation as normal SUEWS configuration loading
- **Same Error Types**: Same Pydantic ValidationError types and messages
- **Same Constraints**: All model validators and field validators apply identically

### Model-Ready Guarantee

When Phase C passes, the configuration is **guaranteed** to load successfully in SUEWS simulations without further validation errors.

## Output Files Structure

### Updated YAML File (`updated_<filename>.yml`)

```yaml
# ==============================================================================
# Updated YAML
# ==============================================================================
#
# This file has been updated by the SUEWS processor and is the updated version of the user provided YAML.
# Details of changes are in the generated report.
#
# ==============================================================================

name: Pydantic Validated Configuration
model:
  physics:
    netradiationmethod: 2
    emissionsmethod: 2
    stebbsmethod: 1
sites:
- properties:
    lat: 51.5074
    lng: -0.1278
    stebbs:
      InternalMassConvectionCoefficient: 5.0
```

### Validation Report (`report_<filename>.txt`)

#### When Phase C Fails (Conditional Validation Error)

```text
# SUEWS Validation Report
# ==================================================
# Mode: Public
# ==================================================

## ACTION NEEDED
- Found (1) critical Pydantic validation error(s):
-- bldgh: Input should be greater than or equal to 0 [type=greater_than_equal, input_value={'value': -22.0}] For further information visit https://errors.pydantic.dev/2.11/v/greater_than_equal
   Location: sites.123.properties.land_cover.bldgs.bldgh

# ==================================================
```

#### When Phase C Fails (Standard Pydantic Error)

```text
# SUEWS Validation Report
# ==================================================
# Mode: Public
# ==================================================

## ACTION NEEDED
- Found (1) critical Pydantic validation error(s):
-- netradiationmethod: Field required [type=missing, input_value=None] For further information visit https://errors.pydantic.dev/2.11/v/missing
   Location: model.physics.netradiationmethod

# ==================================================
```

#### When All Phases Pass (ABC Pipeline)

```text
# SUEWS Validation Report
# ==================================================
# Mode: Public
# ==================================================

## NO ACTION NEEDED
- Updated (7) parameter(s):
-- initial_states.paved at site [123]: temperature, tsfc, tin → 4.793333530426025 C (Set from CRU data for coordinates (51.51, -0.12) for month 1)
-- initial_states.bldgs at site [123]: temperature, tsfc, tin → 4.793333530426025 C (Set from CRU data for coordinates (51.51, -0.12) for month 1)
-- anthropogenic_emissions.startdls at site [0]: 15.0 → 91 (Calculated DLS start for coordinates (51.51, -0.12))

- Revise (4) warnings/info messages:
-- land_cover.evetr at site [0]: Surface 'evetr' at sites[0].properties.land_cover.evetr has surface fraction 0; active-surface completeness checks skip it, though active schemes may still validate or read parameters under it.
-- land_cover.bsoil at site [0]: Surface 'bsoil' at sites[0].properties.land_cover.bsoil has surface fraction 0; active-surface completeness checks skip it, though active schemes may still validate or read parameters under it.
-- startdls for site KCL: DLS values differ from calculated values based on your location (lat=51.51, lng=-0.12). Check your value (15) against the calculated one (91). You might need to change your startdls.
-- enddls for site KCL: DLS values differ from calculated values based on your location (lat=51.51, lng=-0.12). Check your value (20) against the calculated one (301). You might need to change your enddls.

# ==================================================
```

## Troubleshooting

### Common Phase C Issues

**Issue 1: Missing required physics parameters**

```text
Error: Field required for selected physics options
Location: model.physics.netradiationmethod
Fix: Set appropriate physics method value (not null)
```

**Issue 2: Conditional parameter requirements**

```text
Error: Missing required STEBBS parameters: InternalMassConvectionCoefficient (required when stebbsmethod=1)
Location: sites[0].properties.stebbs
Fix: Provide InternalMassConversionCoefficient value or set stebbsmethod to 0
```

**Issue 3: Physical constraint violations**

```text
Error: z0m_in (1.9) must be less than zdm_in (1.5)
Location: sites[0].properties
Fix: Adjust roughness parameters to satisfy physical constraint
```

**Issue 4: Array length inconsistencies**

```text
Error: Building heights array must have nlayer+1 elements
Location: sites[0].properties.building_layers
Fix: Ensure building layer arrays match nlayer configuration
```

**Issue 5: RSL method requirements**

```text
Error: for rslmethod=2 and bldgs.sfr=0.38, bldgs.faibldg must be set
Location: sites[0].properties.land_cover.bldgs
Fix: Set faibldg parameter when using RSL method with building fractions
```

**Issue 6: Storage heat method requirements**

```text
Error: storageheatmethod=6 → properties.lambda_c must be set and non-null
Location: sites[0].properties
Fix: Set lambda_c parameter when using DyOHM storage heat method
```

### Advanced Validation Features

#### RefValue Wrapper Handling

```python
# Safe value extraction pattern used throughout validators
def _unwrap_value(value):
    """Safely extract value from RefValue wrapper or return direct value."""
    if hasattr(value, 'value'):
        return value.value
    return value
```

#### Cross-Site Validation

```python
for i, site in enumerate(self.sites):
    site_name = getattr(site, "name", f"Site {i}")
    # Apply validation across all sites consistently
```

#### Validation Summary Tracking

```python
self._validation_summary = {
    "total_warnings": 0,
    "sites_with_issues": [],
    "issue_types": set(),
}
```

## Technical Details and Implementation Notes

### Pydantic Configuration

```python
model_config = ConfigDict(
    validate_assignment=True,    # Validate on attribute assignment
    extra="forbid",             # Reject extra fields not in schema
    arbitrary_types_allowed=True # Allow NumPy arrays and custom types
)
```

### Command Line Usage

```bash
# Public mode (default) - runs the unified validator including consistency checks
suews validate user_config.yml --mode public

# Developer mode - allows experimental features
suews validate user_config.yml --mode dev

# Read-only validation without writing output files
suews validate --dry-run user_config.yml
```

## Related Documentation

### Three-Phase Validation System
- [README](README.md) - Overview of the complete three-phase validation system

### Other Validation Phases
- [Phase A Detailed](PHASE_A_DETAILED.md) - Phase A parameter detection and structure validation
- [Phase B Detailed](PHASE_B_DETAILED.md) - Phase B scientific validation and automatic corrections

### SUEWS Configuration
- Complete SUEWS Pydantic validation specifications in the main SUEWS documentation
