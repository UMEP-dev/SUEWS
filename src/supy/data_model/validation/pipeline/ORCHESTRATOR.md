# SUEWS YAML Processor Orchestrator

## Overview

The orchestrator module (`orchestrator.py`) coordinates the three-phase validation system for SUEWS YAML configuration files. It manages workflow execution, file handling, and report generation across all validation phases.

## Architecture

### Core Components

- **Unified Execution**: Runs structural, scientific, and consistency checks in sequence
- **File Management**: Controls staged and final file generation
- **Report Consolidation**: Merges findings across all internal stages into a single report
- **Error Recovery**: Ensures partial results are preserved on failure

### Key Functions

```python
def run_pipeline(
    user_yaml_file: str,
    *,
    mode: str = "public",
    forcing: str = "on",
    science_fixes: str = "suggest",
    continue_on_error: bool = False,
) -> ABCPipelineResult:
    """Main orchestration function for the unified YAML validation pipeline."""
```

## Workflow Execution

### Execution Flow

The orchestrator always runs the unified validation pipeline in order
(structural checks, scientific checks, and model consistency checks):

```text
User Input: config.yml
    ↓
Internal: Structural → Scientific → Consistency
    ↓
Final Output: updated_config.yml, report_config.txt, report_config.json
```

## File Naming Conventions

### Final Output Files

All workflows produce standardised output files:

- **Updated YAML**: `updated_config.yml`
- **Consolidated Report**: `report_config.txt`
- **JSON Sidecar**: `report_config.json`

The final YAML represents the output from the last successful internal stage.

### Cleanup Strategy

The orchestrator ensures only final user-facing files remain:

```python
def create_final_user_files(user_yaml_file, phase_yaml, phase_report):
    """Move phase outputs to standardised final file names."""
    # Standardise file names regardless of pipeline
    # Ensure clean, consistent output for users
```

## Report Consolidation

### Report Merging Logic

The orchestrator consolidates reports from multiple phases into a single, unified document:

```python
def create_consolidated_report(phases_run, no_action_messages, final_report_file, mode):
    """Create consolidated report combining findings from all validation phases."""
    # Merge NO ACTION NEEDED messages from all successful phases
    # Remove duplicate messages automatically
    # Filter orphaned headers (headers with no content)
    # Exclude generic "all passed" messages when specific changes exist
    # Present unified view with consistent formatting
```

**Consolidation Features:**

1. **Deduplication**: Same message appearing in multiple phases is shown only once
2. **Orphaned Header Removal**: Headers with no following content are filtered out
3. **Generic Message Filtering**: Generic "all validations passed" messages excluded when specific changes are listed
4. **Consistent Formatting**: Standardised header format across all pipelines

### Report Structure

The consolidated report uses a harmonised format regardless of pipeline:

```text
# SUEWS Validation Report
# ==================================================
# Mode: {mode}
# ==================================================

## ACTION NEEDED
[Critical issues requiring user attention]

## NO ACTION NEEDED
[Automatic updates and informational items from all phases]

# ==================================================
```
### Recovery Patterns

```python
try:
    phase_c_report = _run_phase_c(...)
    if phase_c_report.has_errors:
        # Preserve the last valid staged YAML alongside the consolidated report
        create_final_user_files(user_yaml, last_valid_yaml, consolidated_report)
except Exception as e:
    # Unexpected error - preserve diagnostic information
    log_error(e)
    create_error_report()
```

## Mode-Specific Behavior

### Public Mode

- Standard validation rules
- User-friendly error messages
- Extra parameters reported as ACTION NEEDED
- No experimental features
- **Pre-validation checks**: Blocks execution if experimental features are detected (stebbsmethod ≠ 0, snowuse ≠ 0)

### Developer Mode

- Same validation logic
- Extra parameters allowed in specific locations
- Experimental features enabled (STEBBS, Snow calculations, SPARTACUS)
- Enhanced diagnostic information
- **No pre-validation restrictions**: All experimental features allowed

## Integration Points

The orchestrator invokes internal stage helpers (`_run_phase_a`, `_run_phase_b`,
`_run_phase_c`) inside one staging directory:

- **Structural stage** (`structure_checks.annotate_missing_parameters`): schema completeness, renames, and optional forcing check.
- **Scientific stage** (`science_checks.run_science_check`): rule catalogue and scientific adjustment planning/application.
- **Consistency stage** (`consistency_checks.run_pydantic_validation`): Pydantic model validation and consistency checks.

## Command Line Interface

### Basic Usage

```bash
# Run unified validation (public mode)
suews validate config.yml

# Run in developer mode
suews validate config.yml --mode dev

# Direct module invocation
python -m supy.data_model.validation.pipeline.orchestrator config.yml --mode public
```

### Options

- `--mode`: Select mode (public, dev)
- `--science-fixes`: Handle scientific transformations (suggest, apply, off) - default: suggest

### Experimental Features Validation

The CLI enforces experimental features restrictions in public mode, providing clear feedback when restricted features are detected:

```bash
$ suews validate config.yml
✗ Configuration contains experimental features restricted in public mode:
  • STEBBS method is enabled (stebbsmethod != 0)

Options to resolve:
  1. Switch to dev mode: --mode dev
  2. Disable experimental features in your YAML file and rerun
     Example: Set stebbsmethod: {value: 0}
```

### Harmonised Terminal Output

Terminal output has been standardised across runs for consistency:

**Success Output:**

```bash
$ suews validate config.yml
✓ Validation successful
Report: report_config.txt
Updated YAML: updated_config.yml
```

**Failure Output (shows final file locations regardless of which stage failed):**

```bash
$ suews validate config.yml
✗ Validation failed
Report: report_config.txt
Updated YAML: updated_config.yml
```

## Performance Considerations

### Optimization Strategies

1. **Lazy Loading**: Import phases only when needed
2. **File Caching**: Reuse parsed YAML across phases
3. **Parallel Validation**: Independent checks run concurrently
4. **Early Exit**: Stop on critical errors when appropriate

### Resource Management

```python
# Efficient file handling
with open(file_path, 'r') as f:
    data = yaml.safe_load(f)
    
# Memory-conscious processing
del large_intermediate_data
gc.collect()
```

## Testing

### Test Coverage

- Unit tests for each phase function
- Integration tests for workflows
- File handling edge cases
- Error recovery scenarios

### Test Patterns

```python
def test_unified_workflow():
    """Test complete unified workflow."""
    result = run_pipeline(
        "test_config.yml",
        mode="public",
    )
    assert not result.has_errors
    assert os.path.exists("updated_test_config.yml")
```

## Best Practices

### For Users

1. Run `suews validate config.yml` for comprehensive validation
2. Use `--dry-run` for read-only CI checks without writing files
3. Review ACTION NEEDED items first

### For Developers

1. Maintain phase independence
2. Preserve backward compatibility
3. Document workflow changes
4. Test error recovery paths

## Future Enhancements

### Planned Features

- Parallel phase execution
- Incremental validation
- Custom phase plugins
- Web service interface

### Extension Points

```python
# Plugin architecture
class ValidationPhase:
    def validate(self, config: dict) -> ValidationResult:
        pass

# Register custom phases
register_phase("custom", CustomValidationPhase())
```

## Related Documentation

- [README](README.md) - System overview
- [Phase A Detailed](PHASE_A_DETAILED.md) - Configuration structure checks and validation
- [Phase B Detailed](PHASE_B_DETAILED.md) - Physics validation checks
- [Phase C Detailed](PHASE_C_DETAILED.md) - Configuration consistency checks and validation