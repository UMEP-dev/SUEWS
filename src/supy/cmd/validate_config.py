#!/usr/bin/env python3
"""
SUEWS Configuration Validator

A user-friendly CLI tool for validating SUEWS YAML configurations.
"""

import click
import yaml
import sys
import os
from contextlib import nullcontext as _nullcontext, redirect_stdout
import io
import logging
from pathlib import Path
from collections.abc import Callable
from typing import Optional, List
import jsonschema
from rich import box
from rich.console import Console
from rich.table import Table
from rich.text import Text

from ..data_model.validation.pipeline.report_writer import (
    sync_text_report_stopping_phase,
)

# Import the new JSON output formatter
try:
    from .json_output import JSONOutput, ErrorCode, ValidationError
except ImportError:
    # Fallback if module not available
    JSONOutput = None
    ErrorCode = None
    ValidationError = None

# Canonical SUEWS CLI JSON envelope (gh#1360 / gh#1368).
from .json_envelope import Envelope, _now_iso, silent_supy_logger

# Orchestrated YAML processor phases (A/B/C)
try:
    from ..data_model.validation.pipeline.orchestrator import (
        validate_input_file as _processor_validate_input_file,
        setup_output_paths as _processor_setup_output_paths,
        run_phase_a as _processor_run_phase_a,
        run_phase_b as _processor_run_phase_b,
        run_phase_c as _processor_run_phase_c,
        create_final_user_files as _processor_create_final_user_files,
        CRITICAL_PHYSICS_PARAMS,
        copy_report_with_json as _processor_copy_report_with_json,
        move_report_with_json as _processor_move_report_with_json,
        unlink_report_with_json as _processor_unlink_report_with_json,
    )
except Exception:
    _processor_validate_input_file = None
    _processor_setup_output_paths = None
    _processor_run_phase_a = None
    _processor_run_phase_b = None
    _processor_run_phase_c = None
    _processor_create_final_user_files = None
    CRITICAL_PHYSICS_PARAMS = ()
    _processor_copy_report_with_json = None
    _processor_move_report_with_json = None
    _processor_unlink_report_with_json = None

# Import from supy modules
try:
    from ..data_model.core._yaml_io import safe_load_yaml
    from ..data_model.core.config import SUEWSConfig
    from ..data_model.core.physics_families import flatten_physics_in_config
    from ..data_model.configuration.version import CURRENT_SCHEMA_VERSION
    from ..data_model.configuration.publisher import generate_json_schema
except ImportError:
    # Fallback for direct script execution
    import sys

    sys.path.append(str(Path(__file__).parent.parent.parent))
    from supy.data_model.core._yaml_io import safe_load_yaml
    from supy.data_model.core.config import SUEWSConfig
    from supy.data_model.core.physics_families import flatten_physics_in_config
    from supy.data_model.configuration.version import CURRENT_SCHEMA_VERSION
    from supy.data_model.configuration.publisher import generate_json_schema

console = Console()


def _console_text(value: str, style: str = "") -> Text:
    """Keep user text literal, escaping every non-ASCII character as ``\\uXXXX``.

    Validator output is ASCII-only (0x00..0x7F) whatever the stream encoding.
    """
    return Text(value.encode("ascii", errors="backslashreplace").decode("ascii"), style=style)


def _status_text(message: str, ok: bool) -> Text:
    marker = "[OK]" if ok else "[X]"
    return _console_text(f"{marker} {message}", "green" if ok else "red")


# Field names the dry run removes from its copy when their scheme is off
# (gh#2363). The Phase A pre-check reads the read conditions declared on the
# schema instead (gh#2686); moving the dry run onto them is outside that
# change, so these sets are the dry run's own until it does.
_EHC_IMPLICIT_PHYSICS_FIELDS = frozenset(
    {
        "control_ehc_stability",
        "control_ehc_initial_profile",
        "resistance_ehc_indoor_roof",
        "resistance_ehc_indoor_wall",
    }
)
_BIOGENIC_CO2_SURFACE_FIELDS = frozenset(
    {
        "alpha_bio_co2",
        "beta_bio_co2",
        "beta_enh_bioco2",
        "alpha_enh_bioco2",
        "resp_a",
        "resp_b",
        "min_res_bioco2",
        "theta_bio_co2",
    }
)
_OHM_SURFACE_FIELDS = frozenset(
    {
        "ohm_coef",
        "ohm_threshsw",
        "ohm_threshwd",
        "ohm_threshold_summer_winter",
        "ohm_threshold_wet_dry",
    }
)
_SNOW_SURFACE_FIELDS = frozenset({"snowpacklimit", "snowpack_limit"})
_SPARTACUS_ONLY_VL_FIELDS = frozenset(
    {"veg_frac", "veg_scale", "veg_ext", "roofs", "walls"}
)


def _normalise_config_for_current_schema(config: object) -> object:
    """Fold current readable physics forms and numeric-string ``sfr`` on a copy.

    Matches ``ValidationEngine``, ``SUEWSConfig.from_yaml``, and
    ``coerce_land_cover_fraction`` so dry-run accepts the current readable
    forms and valid numeric-string ``sfr`` scalars consistently under
    ``suggest``, ``off``, and ``apply``, while invalid strings and booleans
    stay untouched. Older spellings and forms are not rewritten: the loader
    refuses them in a current file, and so does the dry run (gh#2671).
    """
    if not isinstance(config, dict):
        return config
    from ..data_model.core.type import (
        is_anthropogenic_emissions_active,
        site_any_veg_active,
        site_non_water_active,
        site_rsl_may_run,
        site_runoff_to_water_active,
    )
    from ..data_model.validation.pipeline.phase_a import (
        _resolve_phase_a_physics_context,
        _surface_thermal_layer_contract,
    )
    from ..data_model.validation.rules.hard_invariants import (
        coerce_land_cover_fraction,
        is_modelled_irrigation_active,
    )
    from ..data_model.validation.normalise import normalise_config

    schema_cfg = normalise_config(config).data
    model = schema_cfg.get("model")
    # Strip inactive scheme-gated fields on the schema copy so current JSON
    # Schema matches the conditional SUEWSConfig contract (gh#2363) without
    # modifying schema.json; active fields remain strictly validated by both
    # Draft7Validator and SUEWSConfig.from_yaml().
    physics = model.get("physics") if isinstance(model, dict) else None
    has_physics = isinstance(physics, dict) and bool(physics)
    ctx = _resolve_phase_a_physics_context(schema_cfg) if has_physics else None
    if has_physics and ctx is not None:
        if not ctx["ohm_active"]:
            physics.pop("ohm_inc_qf", None)
        if ctx["stebbs_code"] == 0 and isinstance(physics.get("stebbs"), dict):
            stebbs_phys = physics["stebbs"]
            for key in list(stebbs_phys.keys()):
                if key not in ("enabled", "parameters"):
                    stebbs_phys.pop(key, None)
        if ctx["sh_code"] is not None and ctx["sh_code"] != 5:
            physics.pop("ehc_surface_coupling", None)
        if (ctx["sh_code"] is not None and ctx["sh_code"] != 5) or (
            ctx["ehc_coupling_code"] == 0
        ):
            for key in _EHC_IMPLICIT_PHYSICS_FIELDS:
                physics.pop(key, None)
    water_use_raw = (
        physics["water_use"]
        if isinstance(physics, dict) and "water_use" in physics
        else 0
    )
    sites = schema_cfg.get("sites")
    if isinstance(sites, list):
        for site in sites:
            if not isinstance(site, dict):
                continue
            props = site.get("properties")
            if isinstance(props, dict):
                irr = props.get("irrigation")
                if isinstance(irr, dict) and not is_modelled_irrigation_active(
                    water_use_raw, irr
                ):
                    for key in (
                        "ie_start",
                        "ie_end",
                        "faut",
                        "wuprofa_24hr",
                        "wuprofm_24hr",
                    ):
                        irr.pop(key, None)
                land_cover = props.get("land_cover")
                if ctx is not None:
                    if not ctx["spartacus_active"]:
                        props.pop("spartacus", None)
                    if not ctx["vl_active"]:
                        props.pop("vertical_layers", None)
                    elif isinstance(props.get("vertical_layers"), dict):
                        vl_dict = props["vertical_layers"]
                        if not ctx["spartacus_active"]:
                            for key in _SPARTACUS_ONLY_VL_FIELDS:
                                vl_dict.pop(key, None)
                        elif ctx["sh_code"] is not None and ctx["sh_code"] != 5:
                            # Facet thermal_layers is only active when both EHC and SPARTACUS are active.
                            for facet_key in ("roofs", "walls"):
                                facet_list = vl_dict.get(facet_key)
                                if isinstance(facet_list, list):
                                    for facet in facet_list:
                                        if isinstance(facet, dict):
                                            facet.pop("thermal_layers", None)
                    if ctx["snow_code"] == 0:
                        props.pop("snow", None)
                    elif (
                        isinstance(props.get("snow"), dict)
                        and isinstance(land_cover, dict)
                        and not site_non_water_active(land_cover)
                    ):
                        props["snow"].pop("snow_profile_24hr", None)
                    if ctx["stebbs_code"] == 0:
                        props.pop("building_archetype", None)
                        if not ctx["shared_stebbs_temps"]:
                            props.pop("stebbs", None)
                        elif isinstance(props.get("stebbs"), dict):
                            for key in list(props["stebbs"].keys()):
                                if key not in ctx["shared_stebbs_temps"]:
                                    props["stebbs"].pop(key, None)
                    if ctx["smd_code"] is not None and ctx["smd_code"] != 1:
                        props.pop("soil_observation", None)
                    if not is_anthropogenic_emissions_active(
                        ctx["em_code"]
                    ) and isinstance(props.get("anthropogenic_emissions"), dict):
                        props["anthropogenic_emissions"].pop("co2", None)
                        props["anthropogenic_emissions"].pop("heat", None)
                    if not ctx["roughness_in_active"]:
                        props.pop("z0m_in", None)
                        props.pop("zdm_in", None)
                    if not ctx["narp_active"]:
                        props.pop("narp_trans_site", None)
                    if not ctx["lambda_c_active"]:
                        props.pop("lambda_c", None)
                    if isinstance(land_cover, dict):
                        if not site_non_water_active(land_cover):
                            props.pop("pipe_capacity", None)
                            props.pop("pipecapacity", None)
                        if not site_runoff_to_water_active(land_cover):
                            props.pop("runofftowater", None)
                        if not site_rsl_may_run(ctx["rsl_code"], land_cover):
                            props.pop("n_buildings", None)
                            props.pop("h_std", None)
                if isinstance(land_cover, dict):
                    veg_active = site_any_veg_active(land_cover)
                    for surf_name, surface in land_cover.items():
                        if not isinstance(surface, dict):
                            continue
                        if "sfr" in surface:
                            raw_sfr = surface["sfr"]
                            if isinstance(raw_sfr, str):
                                parsed = coerce_land_cover_fraction(raw_sfr)
                                if parsed is not None:
                                    surface["sfr"] = parsed
                            elif isinstance(raw_sfr, dict) and isinstance(
                                raw_sfr.get("value"), str
                            ):
                                parsed = coerce_land_cover_fraction(raw_sfr["value"])
                                if parsed is not None:
                                    raw_sfr["value"] = parsed
                        if ctx is not None:
                            if ctx["smd_code"] is not None and ctx["smd_code"] != 1:
                                surface.pop("soil_field_capacity", None)
                            if ctx["snow_code"] == 0:
                                for key in _SNOW_SURFACE_FIELDS:
                                    surface.pop(key, None)
                            if not ctx["ohm_active"]:
                                for key in _OHM_SURFACE_FIELDS:
                                    surface.pop(key, None)
                            if not ctx["bioco2_active"]:
                                for key in _BIOGENIC_CO2_SURFACE_FIELDS:
                                    surface.pop(key, None)
                            require_all_tl, check_supplied_k_cp = (
                                _surface_thermal_layer_contract(
                                    ctx["sh_code"], surf_name
                                )
                            )
                            if not require_all_tl and not check_supplied_k_cp:
                                surface.pop("thermal_layers", None)
                            elif not require_all_tl and check_supplied_k_cp:
                                tl_raw = surface.get("thermal_layers")
                                if tl_raw is None:
                                    surface.pop("thermal_layers", None)
                                elif isinstance(tl_raw, dict):
                                    tl_raw.pop("dz", None)
                                    for tl_key in ("k", "rho_cp"):
                                        entry = tl_raw.get(tl_key)
                                        if entry is None or (
                                            isinstance(entry, dict)
                                            and "value" in entry
                                            and entry["value"] is None
                                        ):
                                            tl_raw.pop(tl_key, None)
                            if not veg_active:
                                surface.pop("lai", None)
                            sfr_num = coerce_land_cover_fraction(
                                surface["sfr"].get("value")
                                if isinstance(surface.get("sfr"), dict)
                                else surface.get("sfr")
                            )
                            if surf_name != "water" and sfr_num == 0.0:
                                surface.pop("waterdist", None)
            initial_states = site.get("initial_states")
            if ctx is not None and isinstance(initial_states, dict):
                if not ctx["spartacus_active"]:
                    initial_states.pop("roofs", None)
                    initial_states.pop("walls", None)
                if ctx["sh_code"] is not None and ctx["sh_code"] != 5:
                    for state_val in initial_states.values():
                        if isinstance(state_val, dict):
                            state_val.pop("temperature", None)
                            wrapped_list = state_val.get("value")
                            if isinstance(wrapped_list, list):
                                for facet_state in wrapped_list:
                                    if isinstance(facet_state, dict):
                                        facet_state.pop("temperature", None)
                        elif isinstance(state_val, list):
                            for facet_state in state_val:
                                if isinstance(facet_state, dict):
                                    facet_state.pop("temperature", None)
    return schema_cfg


def validate_single_file(
    file_path: Path,
    schema: dict,
    show_details: bool = True,
    schema_version: Optional[str] = None,
    *,
    run_schema: bool = True,
    run_pydantic: bool = True,
    run_critical_physics: bool = True,
    warnings: Optional[List] = None,
) -> tuple[bool, List]:
    """
    Validate a single configuration file.

    ``run_critical_physics`` and ``run_pydantic`` together are the model
    check; ``--stop-on-error`` dry runs defer both until the structural and
    scientific checks report no blocking error.

    Returns:
        Tuple of (is_valid, list_of_errors)
        Errors can be strings or ValidationError objects
    """
    errors = []

    try:
        # Load configuration (PyYAML timestamp construction can raise ValueError
        # for invalid unquoted dates such as 2026-02-30).
        with open(file_path, "r", encoding="utf-8") as f:
            try:
                config = safe_load_yaml(f)
            except ValueError as e:
                raise yaml.YAMLError(str(e)) from e

        target_is_current = (
            schema_version is None or schema_version == CURRENT_SCHEMA_VERSION
        )

        # Read the label as the loader does (``to_current_schema``): a file
        # labelled with an older schema is checked after the same in-memory
        # conversion ``suews run`` applies, with a warning; a label with no
        # route is an error. An explicit older target version is a
        # schema-only check and reads the file as written.
        if target_is_current:
            from ..util.converter.yaml_upgrade import (
                YamlUpgradeError,
                to_current_schema,
            )

            try:
                current = to_current_schema(config)
            except YamlUpgradeError as exc:
                current = None
                message = str(exc)
                if ValidationError:
                    errors.append(
                        ValidationError(
                            code=ErrorCode.SCHEMA_VERSION_MISMATCH,
                            message=message,
                            location=str(file_path),
                        )
                    )
                else:
                    errors.append(message)
            if current is not None and current.source_label is not None:
                config = current.document
                notice = (
                    f"Configuration is labelled schema {current.source_label}; "
                    f"checked after converting it in memory to "
                    f"{CURRENT_SCHEMA_VERSION}. Run `suews convert` to save the "
                    "converted file."
                )
                if warnings is not None:
                    warnings.append(notice)
                for advisory in current.advisories:
                    if warnings is not None:
                        warnings.append(advisory)

        flatten_physics_in_config(config)

        # Validate against schema (coercing valid numeric-string sfr scalars on
        # a copy for current schema so dry-run aligns with Phase B/C/Pydantic;
        # skipped when ABC --science-fixes apply validates the effective
        # transformed document through ValidationEngine).
        if run_schema:
            schema_input = (
                _normalise_config_for_current_schema(config)
                if target_is_current
                else config
            )
            validator = jsonschema.Draft7Validator(schema)
            validation_errors = list(validator.iter_errors(schema_input))

            if validation_errors:
                for error in validation_errors:
                    path = " -> ".join(str(p) for p in error.path) if error.path else "root"
                    if ValidationError and ErrorCode:
                        # Categorize the error based on its content
                        if "required" in error.message.lower():
                            code = ErrorCode.MISSING_REQUIRED_FIELD
                        elif "type" in error.message.lower():
                            code = ErrorCode.TYPE_ERROR
                        else:
                            code = ErrorCode.INVALID_VALUE

                        errors.append(
                            ValidationError(
                                code=code,
                                message=error.message,
                                field=path,
                                location=str(file_path),
                            )
                        )
                    else:
                        errors.append(f"{path}: {error.message}")

        # Structural-presence check for critical physics parameters (gh#1409).
        # Shared with Phase C (`collect_critical_physics_issues`) so CLI
        # dry-run, staged `-p C`, and Python `validate_config(..., pipeline="C")`
        # agree on omitted required physics switches (top-level and STEBBS).
        if (
            target_is_current
            and run_critical_physics
            and CRITICAL_PHYSICS_PARAMS
            and isinstance(config, dict)
            and isinstance(config.get("model", {}), dict)
        ):
            from ..data_model.validation.pipeline.phase_c import (
                collect_critical_physics_issues,
            )

            for phys_issue in collect_critical_physics_issues(
                config, check_missing=True
            ):
                if not phys_issue.code.startswith("C.MISSING_PARAM."):
                    continue
                field_path = phys_issue.yaml_path or "model.physics"
                if ValidationError and ErrorCode:
                    errors.append(
                        ValidationError(
                            code=ErrorCode.MISSING_REQUIRED_FIELD,
                            message=phys_issue.message,
                            field=field_path,
                            location=str(file_path),
                        )
                    )
                else:
                    errors.append(phys_issue.message)

        # Try configuration consistency validation for additional checks.
        # Mirror schema_cli: explicit older target versions stay schema-only,
        # while default/current validation follows the public from_yaml() path
        # plus the Phase C shared land-cover fraction sum check (without
        # tightening raw SUEWSConfig loading).
        if target_is_current and run_pydantic:
            try:
                loaded_cfg = SUEWSConfig.from_yaml(str(file_path))
            except Exception as e:
                if ValidationError:
                    errors.append(
                        ValidationError(
                            code=ErrorCode.VALIDATION_FAILED,
                            message=str(e),
                            location=str(file_path),
                            details={"validation_type": "pydantic"},
                        )
                    )
                else:
                    errors.append(
                        f"Configuration consistency validation: {str(e)}"
                    )
            else:
                from ..data_model.validation.pipeline.document import (
                    site_gridid_map,
                )
                from ..data_model.validation.pipeline.phase_c import (
                    _collect_land_cover_sum_issues,
                )
                from ..data_model.validation.pipeline.report_schema import (
                    SEVERITY_ERROR,
                    SEVERITY_WARNING,
                )

                gridid_map = site_gridid_map(config) if isinstance(config, dict) else {}
                for lc_issue in _collect_land_cover_sum_issues(loaded_cfg, gridid_map):
                    field_key = lc_issue.yaml_path or "land_cover.surface_fractions"
                    lc_details = {
                        "phase": "C",
                        "issue_code": lc_issue.code,
                    }
                    if lc_issue.site_index is not None:
                        lc_details["site_index"] = lc_issue.site_index
                    if lc_issue.site_gridid is not None:
                        lc_details["site_gridid"] = lc_issue.site_gridid
                    if lc_issue.severity == SEVERITY_ERROR:
                        if ValidationError and ErrorCode:
                            errors.append(
                                ValidationError(
                                    code=ErrorCode.VALIDATION_FAILED,
                                    message=lc_issue.message,
                                    field=field_key,
                                    location=str(file_path),
                                    details=lc_details,
                                )
                            )
                        else:
                            errors.append(f"{field_key}: {lc_issue.message}")
                    elif (
                        lc_issue.severity == SEVERITY_WARNING
                        and warnings is not None
                    ):
                        warn_entry = {
                            "file": str(file_path),
                            "message": lc_issue.message,
                            "schema_path": field_key,
                            "issue_code": lc_issue.code,
                            "phase": "C",
                        }
                        if lc_issue.site_index is not None:
                            warn_entry["site_index"] = lc_issue.site_index
                        if lc_issue.site_gridid is not None:
                            warn_entry["site_gridid"] = lc_issue.site_gridid
                        warnings.append(warn_entry)

        return (len(errors) == 0, errors)

    except yaml.YAMLError as e:
        if ValidationError:
            return (
                False,
                [
                    ValidationError(
                        code=ErrorCode.INVALID_YAML,
                        message=str(e),
                        location=str(file_path),
                    )
                ],
            )
        return (False, [f"YAML parsing error: {e}"])
    except FileNotFoundError:
        if ValidationError:
            return (
                False,
                [
                    ValidationError(
                        code=ErrorCode.FILE_NOT_FOUND,
                        message=f"File not found: {file_path}",
                        location=str(file_path),
                    )
                ],
            )
        return (False, [f"File not found: {file_path}"])
    except Exception as e:
        if ValidationError:
            return (
                False,
                [
                    ValidationError(
                        code=ErrorCode.VALIDATION_FAILED,
                        message=str(e),
                        location=str(file_path),
                    )
                ],
            )
        return (False, [f"Unexpected error: {e}"])


def _validation_issues_text(errors: list[dict | str]) -> Text:
    """Render issue paths and reasons literally, retaining the summary limit."""
    lines = []
    for error in errors[:3]:
        if isinstance(error, dict):
            path = (
                error.get("path")
                or error.get("schema_path")
                or error.get("field")
                or error.get("location")
            )
            message = error.get("message", "")
            lines.append(f"{path}: {message}" if path else message)
        else:
            lines.append(error)
    if len(errors) > 3:
        lines.append(f"... and {len(errors) - 3} more")
    # Field paths and validator messages can contain brackets. They are data,
    # not Rich markup (for example RefValue[int] or [type=int_parsing]).
    return _console_text("\n".join(lines))


def _emit_validation_envelope(
    results: List[dict],
    schema_version: Optional[str],
    started_at: str,
) -> bool:
    """Emit the canonical Envelope for a list of per-file validation results.

    Each ``results`` entry is the same dict shape that the validator
    pipeline already constructs (``file``, ``valid``, ``errors``,
    ``error_count``); ``errors`` may hold ``ValidationError.to_dict()``
    payloads or plain strings.

    Returns
    -------
    bool
        ``True`` when every file validated cleanly. Callers use this to
        choose the process exit code.
    """
    all_valid = all(r["valid"] for r in results)

    list_errors: List[dict] = []
    list_warnings: List[dict | str] = []
    for record in results:
        for warn in record.get("warnings") or []:
            list_warnings.append(warn)
        if record["valid"]:
            continue
        for err in record["errors"]:
            if isinstance(err, dict):
                schema_path = (
                    err.get("path") or err.get("field") or err.get("location")
                )
                message = err.get("message", "")
                envelope_err = {
                    "file": record["file"],
                    "message": message,
                    "schema_path": schema_path,
                    "hint": message,
                }
                for key in (
                    "code",
                    "code_name",
                    "severity",
                    "site_gridid",
                    "site_index",
                    "issue_code",
                    "phase",
                ):
                    if err.get(key) is not None:
                        envelope_err[key] = err[key]
                details = err.get("details")
                if isinstance(details, dict):
                    for key in ("site_gridid", "site_index", "issue_code", "phase"):
                        if details.get(key) is not None and key not in envelope_err:
                            envelope_err[key] = details[key]
                list_errors.append(envelope_err)
            else:
                list_errors.append({
                    "file": record["file"],
                    "message": str(err),
                    "schema_path": None,
                    "hint": str(err),
                })

    from ..data_model.validation.readiness import combine_verdicts

    file_verdicts = [
        record["verdict"]
        for record in results
        if record.get("verdict") is not None
    ]
    overall_verdict = (
        combine_verdicts(file_verdicts)
        if file_verdicts
        else ("config_runnable" if all_valid else "cannot_run")
    )

    data = {
        "schema_version": schema_version,
        "files": [
            {
                "file": record["file"],
                "valid": record["valid"],
                "error_count": record.get("error_count", 0),
                **(
                    {"verdict": record["verdict"]}
                    if record.get("verdict") is not None
                    else {}
                ),
            }
            for record in results
        ],
        "is_valid": all_valid,
        "verdict": overall_verdict,
    }

    command_str = " ".join(sys.argv) if sys.argv else "suews validate"
    if all_valid:
        Envelope.success(
            data=data,
            warnings=list_warnings or None,
            command=command_str,
            started_at=started_at,
        ).emit()
    else:
        Envelope.error(
            errors=list_errors,
            warnings=list_warnings or None,
            command=command_str,
            data=data,
            started_at=started_at,
        ).emit()
    return all_valid


# Routine unchecked-surface / disabled-consistency advisories emitted on the
# canonical sample_config.yml; dry-run suppresses only these exact codes so
# clean sample configs keep Envelope status="success" while genuine warnings
# (SPARTACUS land-cover/morphology mismatches, skipped seasonal checks,
# land-cover drift, missing timezone, etc.) surface normally.
_DRY_RUN_SUPPRESSED_ADVISORY_CODES = frozenset(
    {
        "LAND_COVER.LAND_COVER_PAVED",
        "LAND_COVER.LAND_COVER_BLDGS",
        "LAND_COVER.LAND_COVER_EVETR",
        "LAND_COVER.LAND_COVER_DECTR",
        "LAND_COVER.LAND_COVER_GRASS",
        "LAND_COVER.LAND_COVER_BSOIL",
        "LAND_COVER.LAND_COVER_WATER",
        "MODEL_OPTIONS.SAME_ALBEDO_WALL",
        "MODEL_OPTIONS.SAME_ALBEDO_ROOF",
        "MODEL_OPTIONS.SAME_EMISSIVITY_WALL",
        "MODEL_OPTIONS.SAME_EMISSIVITY_ROOF",
    }
)


def _append_engine_contract_errors(path: Path, errors: list) -> None:
    """Add configuration-only engine-contract errors beside other errors.

    Collecting every issue, an error elsewhere must not hide an independent
    engine-contract error (a missing drainage block, for example); the
    readiness checks that would report it run only on a clean configuration.
    """
    from ..data_model.validation.readiness import (
        engine_contract_issues_alongside_errors,
    )

    reported = [getattr(err, "message", str(err)) for err in errors]
    try:
        issues = engine_contract_issues_alongside_errors(
            None, source_path=path, reported_messages=reported
        )
    except Exception:
        return
    for issue in issues:
        if ValidationError and ErrorCode:
            errors.append(
                ValidationError(
                    code=ErrorCode.VALIDATION_FAILED,
                    message=issue.message,
                    field=issue.yaml_path or "runtime",
                    location=str(path),
                    details={"issue_code": issue.code, "phase": issue.phase},
                )
            )
        else:
            errors.append(issue.message)


def _append_dry_run_engine_errors(
    path: Path,
    *,
    pipeline: str,
    mode: str,
    forcing: str,
    errors: List,
    target_is_current: bool,
    science_fixes: str = "suggest",
    continue_on_error: bool = True,
    warnings: Optional[List] = None,
    deferred_model_check: Callable[[], list] | None = None,
) -> str:
    """Augment dry-run errors with unified public-mode and in-memory A/B/C checks.

    ``deferred_model_check`` (used with ``--stop-on-error``) runs the model
    check only once the earlier checks and the in-memory engine report no
    blocking error, and before the readiness checks, so the run stops at the
    first stage that fails.

    Returns the canonical Tree-2 readiness verdict for *path*.
    """
    if not target_is_current:
        return "cannot_run" if errors else "partial"

    # Skip downstream checks when YAML itself failed to load or does not exist.
    if ErrorCode is not None:
        fatal_codes = {ErrorCode.INVALID_YAML, ErrorCode.FILE_NOT_FOUND}
        if any(getattr(err, "code", None) in fatal_codes for err in errors):
            return "cannot_run"

    from ..data_model.validation.engine import (
        ValidationEngine,
        build_experimental_feature_issues,
    )
    from ..data_model.validation.pipeline.report_schema import (
        SEVERITY_ERROR,
        SEVERITY_WARNING,
    )
    from ..data_model.validation.readiness import (
        evaluate_runtime_readiness_for_config,
    )

    if pipeline != "ABC":
        try:
            raw_data = safe_load_yaml(path.read_text(encoding="utf-8"))
        except Exception as exc:
            if ValidationError and ErrorCode:
                errors.append(
                    ValidationError(
                        code=ErrorCode.INVALID_YAML,
                        message=f"Could not read YAML for extended validation: {exc}",
                        field="",
                        location=str(path),
                    )
                )
            else:
                errors.append(f"Could not read YAML for extended validation: {exc}")
            return "cannot_run"

        for policy_issue in build_experimental_feature_issues(
            raw_data, mode=mode, phase=pipeline
        ):
            if policy_issue.severity == SEVERITY_ERROR:
                msg = (
                    f"{policy_issue.message} (restricted in public mode; "
                    "use --mode dev or disable this feature)"
                )
                if ValidationError and ErrorCode:
                    errors.append(
                        ValidationError(
                            code=ErrorCode.VALIDATION_FAILED,
                            message=msg,
                            field=policy_issue.yaml_path or "model.physics",
                            location=str(path),
                            details={
                                "code": "experimental_features_restricted",
                                "issue_code": policy_issue.code,
                                "phase": pipeline,
                            },
                        )
                    )
                else:
                    errors.append(msg)
            elif policy_issue.severity == SEVERITY_WARNING and warnings is not None:
                warnings.append({
                    "file": str(path),
                    "message": policy_issue.message,
                    "schema_path": policy_issue.yaml_path or "model.physics",
                    "issue_code": policy_issue.code,
                    "phase": pipeline,
                })
        return "cannot_run" if errors else "partial"

    # With --stop-on-error the run stops at the first stage that fails: the
    # file check above has already failed, so the engine does not run.
    if not continue_on_error and errors:
        return "cannot_run"

    engine_pipeline = "ABC" if science_fixes == "apply" else "AB"
    try:
        engine_report = ValidationEngine().validate(
            path,
            pipeline=engine_pipeline,
            mode=mode,
            forcing=forcing,
            science_fixes=science_fixes,
            continue_on_error=continue_on_error,
            _internal=True,
        )
    except Exception as exc:
        if ValidationError and ErrorCode:
            errors.append(
                ValidationError(
                    code=ErrorCode.VALIDATION_FAILED,
                    message=f"Extended A/B/C dry-run validation failed: {exc}",
                    field="pipeline",
                    location=str(path),
                    details={"code": "dry_run_engine_error"},
                )
            )
        else:
            errors.append(f"Extended A/B/C dry-run validation failed: {exc}")
        return "incomplete"

    if warnings is not None:
        seen_warn_keys: set[tuple[int | None, str]] = {
            (w.get("site_index"), w.get("message", ""))
            for w in warnings
            if isinstance(w, dict)
        }
        for warn_issue in engine_report.warnings:
            if warn_issue.code in _DRY_RUN_SUPPRESSED_ADVISORY_CODES:
                continue
            if warn_issue.code.endswith(".PIPELINE.SCHEMA_CONVERTED"):
                # The file check above already reported the conversion and its
                # advisories; the engine's own notice would repeat them.
                continue
            warn_key = (warn_issue.site_index, warn_issue.message)
            if warn_key in seen_warn_keys:
                continue
            seen_warn_keys.add(warn_key)
            warn_entry = {
                "file": str(path),
                "message": warn_issue.message,
                "schema_path": warn_issue.yaml_path or f"phase_{warn_issue.phase.lower()}",
                "issue_code": warn_issue.code,
                "phase": warn_issue.phase,
            }
            if warn_issue.site_index is not None:
                warn_entry["site_index"] = warn_issue.site_index
            if warn_issue.site_gridid is not None:
                warn_entry["site_gridid"] = warn_issue.site_gridid
            warnings.append(warn_entry)

    if not engine_report.has_errors:
        if deferred_model_check is not None and not errors:
            errors.extend(deferred_model_check())
        if errors:
            return "cannot_run"
        if engine_pipeline == "ABC":
            return engine_report.verdict
        # For science_fixes != "apply", validate_single_file already completed
        # Phase C checks while ValidationEngine completed Phases A + B.
        # Always evaluate configuration-only engine invariants (validate_for_engine)
        # and, when forcing == "on", runtime readiness checks.
        rt_issues, rt_records = evaluate_runtime_readiness_for_config(
            None,
            source_path=path,
            forcing=forcing,
            phases=engine_report.phases,
        )
        if rt_issues:
            for issue in rt_issues:
                if ValidationError and ErrorCode:
                    errors.append(
                        ValidationError(
                            code=ErrorCode.VALIDATION_FAILED,
                            message=issue.message,
                            field=issue.yaml_path or "runtime",
                            location=str(path),
                            details={"issue_code": issue.code, "phase": issue.phase},
                        )
                    )
                else:
                    errors.append(issue.message)
            return "cannot_run"
        from ..data_model.validation.pipeline.phase_b_rules.rules_core import (
            compute_config_verdict,
        )

        combined_evals = [
            *engine_report.rule_evaluations,
            *(rec.to_dict() for rec in rt_records),
        ]
        return compute_config_verdict(
            rule_evaluations=combined_evals,
            config_checked=True,
        )

    covered_missing_fields = {
        getattr(err, "field", None)
        for err in errors
        if ErrorCode is not None
        and getattr(err, "code", None) == ErrorCode.MISSING_REQUIRED_FIELD
    }
    existing_global_keys: set[tuple[str, str]] = set()
    existing_global_messages: set[str] = set()
    existing_site_keys: set[tuple[int, str, str]] = set()
    existing_site_messages: set[tuple[int, str]] = set()
    for err in errors:
        field_val = getattr(err, "field", "") or ""
        msg_val = getattr(err, "message", str(err))
        details = getattr(err, "details", None)
        site_idx = (
            details.get("site_index")
            if isinstance(details, dict) and "site_index" in details
            else None
        )
        if site_idx is not None:
            existing_site_keys.add((site_idx, field_val, msg_val))
            existing_site_messages.add((site_idx, msg_val))
        else:
            existing_global_keys.add((field_val, msg_val))
            existing_global_messages.add(msg_val)

    for issue in engine_report.errors:
        if (
            issue.code == "A.MISSING_PARAM.CRITICAL"
            or issue.code.startswith("C.MISSING_PARAM.")
        ) and issue.yaml_path in covered_missing_fields:
            continue
        if issue.code in {
            "A.PIPELINE.FILE_NOT_FOUND",
            "A.PIPELINE.YAML_PARSE_ERROR",
            "A.PIPELINE.YAML_NOT_MAPPING",
            "B.PIPELINE.FILE_NOT_FOUND",
            "B.PIPELINE.YAML_PARSE_ERROR",
            "C.PIPELINE.YAML_PARSE_ERROR",
            "C.PIPELINE.YAML_NOT_MAPPING",
        } and errors:
            continue
        if issue.code.endswith(".PIPELINE.SCHEMA_VERSION") and errors:
            # The file check above already refused the unreadable label.
            continue
        if issue.code.endswith(".PIPELINE.SPELLING_CLASH") and any(
            issue.message in message
            for message in (
                *existing_global_messages,
                *(message for _, message in existing_site_messages),
            )
        ):
            # The file check above met the same clash in the loader, whose
            # message wraps the clash's own.
            continue
        field_key = issue.yaml_path or f"phase_{issue.phase.lower()}"
        if issue.site_index is not None:
            site_key = (issue.site_index, field_key, issue.message)
            site_msg_key = (issue.site_index, issue.message)
            if site_key in existing_site_keys or site_msg_key in existing_site_messages:
                continue
            existing_site_keys.add(site_key)
            existing_site_messages.add(site_msg_key)
        else:
            global_key = (field_key, issue.message)
            if (
                global_key in existing_global_keys
                or issue.message in existing_global_messages
            ):
                continue
            existing_global_keys.add(global_key)
            existing_global_messages.add(issue.message)

        issue_details = {
            "phase": issue.phase,
            "issue_code": issue.code,
        }
        if issue.site_index is not None:
            issue_details["site_index"] = issue.site_index
        if issue.site_gridid is not None:
            issue_details["site_gridid"] = issue.site_gridid

        if ValidationError and ErrorCode:
            errors.append(
                ValidationError(
                    code=ErrorCode.VALIDATION_FAILED,
                    message=issue.message,
                    field=field_key,
                    location=str(path),
                    details=issue_details,
                )
            )
        else:
            prefix = f"{issue.yaml_path}: " if issue.yaml_path else ""
            errors.append(f"{prefix}{issue.message}")

    # Preserve blocking evaluation records that had no SEVERITY_ERROR issue
    # (for example, an incomplete rule or a completed blocking record whose
    # issue carried WARNING severity with verdict="needs_input").
    covered_error_rule_ids = {
        issue.rule_id for issue in engine_report.errors if issue.rule_id
    }
    issues_by_rule: dict[str, list] = {}
    for any_issue in engine_report.issues:
        if any_issue.rule_id:
            issues_by_rule.setdefault(any_issue.rule_id, []).append(any_issue)

    for rec in engine_report.rule_evaluations:
        rec_status = rec.get("status")
        is_blocking_rec = rec_status == "incomplete" or (
            rec_status == "completed"
            and (bool(rec.get("blocks")) or rec.get("verdict") == "needs_input")
        )
        if not is_blocking_rec:
            continue
        rec_rule_id = rec.get("rule_id") or "validation_rule"
        if rec_rule_id in covered_error_rule_ids:
            continue
        covered_error_rule_ids.add(rec_rule_id)
        linked = issues_by_rule.get(rec_rule_id, [])
        if linked:
            first_issue = linked[0]
            msg = first_issue.message
            field_key = first_issue.yaml_path or f"rule.{rec_rule_id}"
            issue_details = {
                "phase": first_issue.phase,
                "issue_code": first_issue.code,
                "rule_id": rec_rule_id,
                "evaluation_status": rec_status,
                "verdict": rec.get("verdict"),
            }
            if first_issue.site_index is not None:
                issue_details["site_index"] = first_issue.site_index
            if first_issue.site_gridid is not None:
                issue_details["site_gridid"] = first_issue.site_gridid
        else:
            err_detail = rec.get("error")
            msg = (
                f"Validation rule '{rec_rule_id}' did not complete: {err_detail}"
                if rec_status == "incomplete" and err_detail
                else (
                    f"Validation rule '{rec_rule_id}' blocked validation "
                    f"(status={rec_status}, verdict={rec.get('verdict')})"
                )
            )
            field_key = f"rule.{rec_rule_id}"
            issue_details = {
                "rule_id": rec_rule_id,
                "evaluation_status": rec_status,
                "verdict": rec.get("verdict"),
            }
        if ValidationError and ErrorCode:
            errors.append(
                ValidationError(
                    code=ErrorCode.VALIDATION_FAILED,
                    message=msg,
                    field=field_key,
                    location=str(path),
                    details=issue_details,
                )
            )
        else:
            errors.append(f"{field_key}: {msg}")

    if not errors:
        fallback_msg = (
            f"Validation report blocked dry-run with verdict '{engine_report.verdict}'"
        )
        if ValidationError and ErrorCode:
            errors.append(
                ValidationError(
                    code=ErrorCode.VALIDATION_FAILED,
                    message=fallback_msg,
                    field="validation_report",
                    location=str(path),
                    details={"verdict": engine_report.verdict},
                )
            )
        else:
            errors.append(fallback_msg)
    return "incomplete" if engine_report.has_incomplete else "cannot_run"


@click.command(name="validate")
@click.argument("files", nargs=-1, type=click.Path(exists=True))
@click.option(
    "--pipeline",
    "-p",
    type=click.Choice(["A", "B", "C", "AB", "AC", "BC", "ABC"]),
    default="ABC",
    show_default=True,
    help="Phase pipeline to run",
)
@click.option(
    "--mode",
    "-m",
    type=click.Choice(["public", "dev"]),
    default="public",
    show_default=True,
    help="Validation mode for phase pipeline",
)
@click.option(
    "--dry-run",
    is_flag=True,
    help="Do not write files; validate only (supports pipeline C and ABC)",
)
@click.option(
    "--format",
    "out_format",
    type=click.Choice(["table", "json"]),
    default="table",
    show_default=True,
    help="Output format for ``--dry-run`` results",
)
@click.option(
    "--schema-version",
    help="Schema version to validate against in ``--dry-run``",
)
@click.option(
    "--forcing",
    "-f",
    type=click.Choice(["on", "off"]),
    default="on",
    show_default=True,
    help="Enable/disable forcing data validation",
)
@click.option(
    "--science-fixes",
    type=click.Choice(["suggest", "apply", "off"]),
    default="suggest",
    show_default=True,
    help="Handle Phase B scientific transformations",
)
@click.option(
    "--continue-on-error/--stop-on-error",
    default=True,
    show_default=True,
    help=(
        "Collect every issue in one run (default), or stop once a stage "
        "(structural, scientific or model check) has reported a blocking "
        "error; the rest of that stage still runs"
    ),
)
@click.pass_context
def cli(
    ctx,
    files,
    pipeline,
    mode,
    dry_run,
    out_format,
    schema_version,
    forcing,
    science_fixes,
    continue_on_error,
):
    """SUEWS Configuration Validator.

    Default behaviour: run the complete validation pipeline on one FILE. Use
    ``-p C --dry-run FILES...`` for read-only schema checks on one or more files;
    use ``suews schema`` for schema lifecycle operations.
    """
    pipeline_source = ctx.get_parameter_source("pipeline")
    if pipeline_source == click.core.ParameterSource.COMMANDLINE:
        from ..data_model.validation.pipeline.renderers import (
            LEGACY_PHASE_DEPRECATION_MESSAGE,
        )

        # A hard stderr line, as for the hyphenated CLI aliases
        # (``suews_cli._emit_deprecation``): a ``DeprecationWarning`` is hidden by
        # Python's default filters outside ``__main__``, and any warning can be
        # silenced by filters set at import time, so a command-line user would
        # never see it. stderr keeps ``--format json`` stdout parseable.
        click.echo(
            "DEPRECATED: "
            + LEGACY_PHASE_DEPRECATION_MESSAGE.format(
                surface=f"The `-p`/`--pipeline {pipeline}` phase selector"
            ),
            err=True,
        )

    # Dry-run handler (read-only validation)
    if dry_run:
        # Only support C and ABC for now
        if pipeline not in ("C", "ABC"):
            console.print(
                _status_text("--dry-run is supported for pipeline C or ABC only", ok=False)
            )
            ctx.exit(2)

        target_version = schema_version
        target_is_current = (
            target_version is None or target_version == CURRENT_SCHEMA_VERSION
        )
        forcing_source = ctx.get_parameter_source("forcing")
        dry_run_forcing = (
            forcing
            if forcing_source == click.core.ParameterSource.COMMANDLINE
            else "off"
        )
        with (
            silent_supy_logger() if out_format == "json" else _nullcontext(),
            redirect_stdout(io.StringIO()) if out_format == "json" else _nullcontext(),
        ):
            schema = generate_json_schema(version=target_version)

        # Pipeline C: allow multiple files; ABC: single file
        if pipeline == "C":
            if not files:
                console.print(
                    _status_text("Provide one or more YAML files for -p C --dry-run", ok=False)
                )
                ctx.exit(2)
            results = []
            all_valid = True
            for file_path in files:
                path = Path(file_path)
                file_warnings: List = []
                with (
                    silent_supy_logger() if out_format == "json" else _nullcontext(),
                    redirect_stdout(io.StringIO())
                    if out_format == "json"
                    else _nullcontext(),
                ):
                    is_valid, errors = validate_single_file(
                        path,
                        schema,
                        show_details=True,
                        schema_version=target_version,
                        warnings=file_warnings,
                    )
                    file_verdict = _append_dry_run_engine_errors(
                        path,
                        pipeline="C",
                        mode=mode,
                        forcing="off",
                        errors=errors,
                        target_is_current=target_is_current,
                        warnings=file_warnings,
                    )
                    is_valid = len(errors) == 0
                if not is_valid:
                    all_valid = False

                # Convert ValidationError objects to dicts for JSON serialization
                error_list = []
                for error in errors:
                    if hasattr(error, "to_dict"):
                        error_list.append(error.to_dict())
                    else:
                        error_list.append(str(error))

                results.append({
                    "file": str(path),
                    "valid": is_valid,
                    "verdict": file_verdict,
                    "errors": error_list if not is_valid else [],
                    "warnings": file_warnings,
                    "error_count": len(errors) if not is_valid else 0,
                })

            if out_format == "json":
                started_at = _now_iso()
                all_valid = _emit_validation_envelope(
                    results, target_version, started_at
                )
            else:
                from ..data_model.validation.readiness import combine_verdicts

                table = Table(title="Validation Results", box=box.ASCII)
                table.add_column("File", style="cyan")
                table.add_column("Status", justify="center")
                table.add_column("Issues", style="yellow")
                for r in results:
                    status = _status_text("Valid" if r["valid"] else "Invalid", r["valid"])
                    issues = _validation_issues_text(
                        r["errors"] if not r["valid"] else r.get("warnings", [])
                    )
                    table.add_row(_console_text(Path(r["file"]).name), status, issues)
                console.print(table)
                overall_verdict = combine_verdicts([r["verdict"] for r in results])
                console.print(
                    f"\n[bold]Summary:[/bold] {sum(1 for r in results if r['valid'])}/{len(results)} files valid (readiness: {overall_verdict})"
                )

            ctx.exit(0 if all_valid else 1)

        # pipeline == ABC dry-run: read-only in-memory A+B+C checks without file writes
        if len(files) != 1:
            console.print(
                _status_text("Provide exactly one YAML file for -p ABC --dry-run", ok=False)
            )
            ctx.exit(2)
        path = Path(files[0])
        abc_warnings: List = []
        apply_transformed_abc = target_is_current and science_fixes == "apply"
        # With --stop-on-error the model check waits for the structural and
        # scientific checks (with or without --science-fixes apply);
        # collecting every issue runs it up front.
        defer_model_check = not continue_on_error
        with (
            silent_supy_logger() if out_format == "json" else _nullcontext(),
            redirect_stdout(io.StringIO()) if out_format == "json" else _nullcontext(),
        ):
            is_valid, errors = validate_single_file(
                path,
                schema,
                show_details=True,
                schema_version=target_version,
                run_schema=not apply_transformed_abc,
                run_pydantic=not apply_transformed_abc and not defer_model_check,
                run_critical_physics=not defer_model_check,
                warnings=abc_warnings,
            )

            def _deferred_model_check() -> list:
                return validate_single_file(
                    path,
                    schema,
                    show_details=True,
                    schema_version=target_version,
                    run_schema=False,
                    run_pydantic=not apply_transformed_abc,
                    warnings=abc_warnings,
                )[1]

            abc_verdict = _append_dry_run_engine_errors(
                path,
                pipeline="ABC",
                mode=mode,
                forcing=dry_run_forcing,
                science_fixes=science_fixes,
                continue_on_error=continue_on_error,
                errors=errors,
                target_is_current=target_is_current,
                warnings=abc_warnings,
                deferred_model_check=(
                    _deferred_model_check if defer_model_check else None
                ),
            )
            if (
                errors
                and continue_on_error
                and target_is_current
                and not apply_transformed_abc
            ):
                _append_engine_contract_errors(path, errors)
            is_valid = len(errors) == 0

        # Convert ValidationError objects to dicts for JSON serialization
        error_list = []
        for error in errors:
            if hasattr(error, "to_dict"):
                error_list.append(error.to_dict())
            else:
                error_list.append(str(error))

        result = [
            {
                "file": str(path),
                "valid": is_valid,
                "verdict": abc_verdict,
                "errors": error_list if not is_valid else [],
                "warnings": abc_warnings,
                "error_count": len(errors) if not is_valid else 0,
            }
        ]
        if out_format == "json":
            started_at = _now_iso()
            _emit_validation_envelope(result, target_version, started_at)
        else:
            table = Table(title="Validation Results", box=box.ASCII)
            table.add_column("File", style="cyan")
            table.add_column("Status", justify="center")
            table.add_column("Issues", style="yellow")
            status = _status_text("Valid" if is_valid else "Invalid", is_valid)
            issues = _validation_issues_text(
                result[0]["errors"] if not is_valid else result[0]["warnings"]
            )
            table.add_row(_console_text(path.name), status, issues)
            console.print(table)
            console.print(
                f"\n[bold]Summary:[/bold] {1 if is_valid else 0}/1 files valid (readiness: {abc_verdict})"
            )
        ctx.exit(0 if is_valid else 1)

    # Non-dry-run: execute pipeline with file writes
    if len(files) != 1:
        console.print(
            _status_text("Provide exactly one YAML FILE for pipeline execution", ok=False)
        )
        ctx.exit(2)
    code = _execute_pipeline(
        file=files[0],
        pipeline=pipeline,
        mode=mode,
        forcing=forcing,
        science_fixes=science_fixes,
        out_format=out_format,
        continue_on_error=continue_on_error,
    )
    ctx.exit(code)


_PRELOADED_YAML_UNSET = object()


def _experimental_features_restriction_with_data(
    user_yaml_file, mode, source_text: str | None = None, *, declash: bool = False
):
    """Return public-mode experimental-feature violations and parsed YAML data.

    *source_text* is the file's text when the caller has already read it;
    the file is then parsed from that text and not opened again (gh#2671).
    With *declash* (the unified run) the violations are judged on the
    document without the duplicates of any value written in two places,
    as the engine judges them (gh#2671).

    Consults ``CANONICAL_BLOCKING_TABLE`` via ``blocking_for_profile`` so
    staged CLI execution enforces the exact same blocking profile gate as
    ``ValidationEngine`` and ``--dry-run`` (Decision 35 / Decision 37).

    Returns
    -------
    tuple
        ``(ok, restrictions, read_error, parsed_data)`` where ``parsed_data`` is
        the unmutated parsed YAML document when checked (so a single CLI
        invocation can hand it to Phase A without re-parsing the same file), or
        ``_PRELOADED_YAML_UNSET`` when experimental features do not block in
        *mode*.
    """
    from ..data_model.validation.engine import (
        blocking_for_profile,
        check_public_mode_restrictions,
        read_without_spelling_clashes,
    )

    if not blocking_for_profile("experimental_feature", mode):
        return True, [], None, _PRELOADED_YAML_UNSET

    try:
        if source_text is not None:
            user_yaml_data = safe_load_yaml(source_text)
        else:
            with open(user_yaml_file, "r", encoding="utf-8") as f:
                user_yaml_data = safe_load_yaml(f)
    except Exception as e:
        return False, [], f"Error reading YAML file: {e}", _PRELOADED_YAML_UNSET

    checked_data = (
        read_without_spelling_clashes(user_yaml_data, first_phase="A")[0]
        if declash
        else user_yaml_data
    )
    restrictions_violated = check_public_mode_restrictions(checked_data)
    if restrictions_violated:
        return False, restrictions_violated, None, user_yaml_data

    return True, [], None, user_yaml_data


def _experimental_features_restriction(user_yaml_file, mode):
    """Return public-mode experimental-feature violations.

    Returns:
        tuple: ``(ok, restrictions, read_error)`` where ``ok`` is false
        when validation should halt.
    """
    ok, restrictions, read_error, _ = _experimental_features_restriction_with_data(
        user_yaml_file, mode
    )
    return ok, restrictions, read_error


def _print_experimental_features_restriction(restrictions_violated, clash_errors=()):
    """Print the legacy table-mode experimental-feature restriction message.

    *clash_errors* (``field``/``message`` mappings) are values written in two
    places, listed beside the restriction because the run stops here.
    """
    console.print(
        _status_text("Configuration contains experimental features restricted in public mode:", ok=False)
    )
    console.print(_console_text("Readiness: cannot_run"))
    for restriction in restrictions_violated:
        console.print(_console_text(f"  - {restriction}"))
    if clash_errors:
        console.print(_console_text("Values written in two places:"))
        for error in clash_errors:
            console.print(
                _console_text(f"  - {error['yaml_path']}: {error['message']}"),
                soft_wrap=True,
            )
    console.print("\n[yellow]Options to resolve:[/yellow]")
    console.print("  1. Switch to dev mode: [cyan]--mode dev[/cyan]")
    console.print("  2. Disable experimental features in your YAML file and rerun")
    console.print("     Example: Set [cyan]stebbs.enabled: {value: false}[/cyan]")


def _check_experimental_features_restriction(user_yaml_file, mode):
    """Check for experimental features that are restricted in public mode.

    Returns:
        bool: True if validation passes (can proceed), False if should halt
    """
    ok, restrictions_violated, read_error = _experimental_features_restriction(
        user_yaml_file, mode
    )
    if ok:
        return True
    if read_error:
        console.print(_status_text(read_error, ok=False))
        console.print(_console_text("Readiness: cannot_run"))
    else:
        _print_experimental_features_restriction(restrictions_violated)
    return False


def _format_phase_output(
    phase, success, input_file, output_file=None, report_file=None, errors=None
):
    """Format phase execution output based on format preference."""
    from ..data_model.validation.pipeline.renderers import (
        warn_legacy_phase_deprecation,
    )

    warn_legacy_phase_deprecation("_format_phase_output()", stacklevel=2)
    if JSONOutput:
        json_formatter = JSONOutput(command="suews-validate")
        output = json_formatter.phase_result(
            phase=phase,
            success=success,
            input_file=str(input_file),
            output_file=str(output_file) if output_file else None,
            report_file=str(report_file) if report_file else None,
            errors=errors if errors else None,
            _internal=True,
        )
        return output
    return None


def _write_consolidated_sidecar(phases: list, report_path) -> None:
    """Write the consolidated multi-phase ``ValidationReport`` JSON sidecar.

    gh#1467: the CLI sidecar (``<report>.json``) carries the full
    multi-phase ``ValidationReport`` (every phase, every severity) so
    non-error informational messages reach machine consumers, not just
    validation errors. The payload is identical to the stdout
    ``--format json`` envelope's ``data.validation_report``.

    This supersedes the Phase-C-only ``PhaseReport`` sidecar that
    ``run_phase_c`` (and the move/copy helpers) leave at this path during
    the pipeline run. A serialisation or I/O failure is swallowed (with a
    ``SUEWS_DEBUG`` note) so a sidecar problem never breaks validation,
    mirroring ``_sync_report_json_paths``.

    Parameters
    ----------
    phases : list
        The ``PhaseReport`` objects for the phases that ran, in order.
    report_path : str or pathlib.Path
        Final text report path; the sidecar is written beside it with a
        ``.json`` suffix.
    """
    if not report_path:
        return

    from ..data_model.validation.pipeline.report_schema import (
        JSON_REPORT_WRITER,
        ValidationReport,
    )

    json_path = Path(report_path).with_suffix(".json")
    try:
        JSON_REPORT_WRITER.write(json_path, ValidationReport(phases=list(phases)))
    except (OSError, TypeError, ValueError) as exc:
        if os.environ.get("SUEWS_DEBUG", "").lower() in ("1", "true", "yes"):
            print(
                f"[DEBUG] consolidated sidecar write failed for {json_path}: {exc}",
                file=sys.stderr,
            )


def _emit_pipeline_result(
    phases: list,
    report_path,
    yaml_path,
    *,
    out_format: str = "table",
    command: str = "suews validate",
    started_at: Optional[str] = None,
) -> int:
    """Prepare legacy non-ABC reports, then render the outcome and exit code.

    ABC uses the shared staged publisher and calls the read-only renderer
    directly. Other pipelines retain their existing finalisation here.
    Honours ``out_format``:

    - ``"table"`` (default) — preserves the legacy text output: status
      banner + ``Report:`` / ``Updated YAML:`` lines printed to console.
    - ``"json"`` — emits a single canonical envelope on stdout. ``data``
      carries the structured ``ValidationReport`` (phase by phase) plus
      pointers to ``report_file`` and ``updated_yaml`` so non-MCP
      consumers can tell when full-pipeline output is available without
      parsing the human-readable report.

    Parameters
    ----------
    phases
        List of :class:`PhaseReport` objects in the order they ran. May
        contain a partial set when an early phase failed and the caller
        bailed out before later phases.
    report_path, yaml_path
        Absolute or workspace-relative paths to the consolidated report
        file and updated YAML.
    out_format
        ``"table"`` or ``"json"``.
    command
        CLI command string for envelope provenance.
    started_at
        ISO 8601 start timestamp for envelope provenance.
    """
    # gh#1467: in a consolidated run the per-phase intermediate artefacts
    # (temp_report*_ reports, updated*_ YAMLs) are merged into and deleted in
    # favour of the single final report/YAML. Their in-memory PhaseReport
    # objects still carry the intermediate paths, so normalise each phase's
    # paths to the surviving artefacts before publishing them — otherwise the
    # JSON sidecar and envelope advertise paths to files that no longer exist.
    if report_path:
        final_text_report = str(report_path)
        final_json_report = str(Path(report_path).with_suffix(".json"))
        for phase_report in phases:
            # The consolidated report supersedes the per-phase reports.
            phase_report.text_report_path = final_text_report
            phase_report.json_report_path = final_json_report
            # Per-phase YAML artefacts are intermediate: a phase's input or
            # output may have been consolidated/deleted, or never produced by
            # a failed phase. Clear any path that no longer resolves rather
            # than mislabel another phase's surviving file as this one's.
            # Paths that still exist (the original user YAML, or the final
            # phase's own output) are left intact, so the surviving final
            # YAML is still attributed to the phase that actually produced it.
            if phase_report.yaml_in and not Path(phase_report.yaml_in).exists():
                phase_report.yaml_in = None
            if phase_report.yaml_out and not Path(phase_report.yaml_out).exists():
                phase_report.yaml_out = None

        sync_text_report_stopping_phase(report_path, phases)

    # gh#1467: persist the consolidated multi-phase ValidationReport as the
    # JSON sidecar next to the final text report, in BOTH table and json
    # output modes (the sidecar is a disk artefact, independent of stdout).
    _write_consolidated_sidecar(phases, report_path)

    return _render_pipeline_result(
        phases,
        report_path if out_format == "json" or (report_path and Path(report_path).exists()) else None,
        yaml_path if out_format == "json" or (yaml_path and Path(yaml_path).exists()) else None,
        out_format=out_format,
        command=command, started_at=started_at,
    )


def _render_pipeline_result(
    phases: list, report_path, yaml_path, *, out_format: str = "table",
    command: str = "suews validate", started_at: str | None = None,
    evidence_dir: Path | None = None, cleanup_warning: str | None = None,
) -> int:
    """Render this invocation's result without reading or writing published files."""
    from ..data_model.validation.pipeline.report_schema import ValidationReport

    ok = not any(phase.has_errors for phase in phases)
    validation_report = ValidationReport(phases=list(phases))
    verdict = validation_report.verdict
    if out_format == "json":
        data = {
            "validation_report": validation_report.to_dict(),
            "verdict": verdict,
            "report_file": str(report_path),
            "updated_yaml": str(yaml_path) if yaml_path else None,
            "phases_run": [p.phase for p in phases],
        }
        warnings = [
            {
                "phase": p.phase,
                "code": issue.code,
                "message": issue.message,
                "severity": issue.severity,
                "yaml_path": issue.yaml_path,
            }
            for p in phases
            for issue in p.issues
            if issue.severity == "WARNING"
        ]
        if evidence_dir:
            data["evidence_dir"] = str(evidence_dir)
        if cleanup_warning:
            warnings.append({
                "code": "temporary_cleanup_failed",
                "message": f"Outputs published; temporary cleanup failed: {cleanup_warning}",
                "path": str(evidence_dir) if evidence_dir else None,
            })
        if ok:
            Envelope.success(
                data=data,
                command=command,
                warnings=warnings,
                started_at=started_at,
            ).emit()
        else:
            errors = [
                {
                    "phase": p.phase,
                    "code": issue.code,
                    "message": issue.message,
                    "severity": issue.severity,
                    "yaml_path": issue.yaml_path,
                }
                for p in phases
                for issue in p.issues
                if issue.severity == "ERROR"
            ]
            Envelope.error(
                errors=errors or [{"message": "Pipeline reported errors"}],
                command=command,
                data=data,
                started_at=started_at,
            ).emit()
        return 0 if ok else 1

    console.print(_status_text("Validation completed" if ok else "Validation failed", ok))
    console.print(_console_text(f"Readiness: {verdict}"))
    if cleanup_warning:
        console.print(_console_text(
            f"Warning: Outputs published; temporary cleanup failed: {cleanup_warning}"
        ))
    if evidence_dir:
        console.print(_console_text(f"Phase evidence: {evidence_dir}"), soft_wrap=True)
    if report_path:
        console.print(_console_text(f"Report: {report_path}"), soft_wrap=True)
    if yaml_path:
        console.print(_console_text(f"Updated YAML: {yaml_path}"), soft_wrap=True)
    return 0 if ok else 1


def _emit_pipeline_startup_error(
    message: str,
    *,
    out_format: str,
    command: str,
    started_at: Optional[str],
    code: str,
    data: Optional[dict] = None,
    verdict: str = "cannot_run",
    extra_errors: Optional[list[dict]] = None,
) -> int:
    """Emit an early pipeline error before phase reports exist.

    *extra_errors* are further errors found before the stop (JSON only;
    the table route prints its own), listed after the main one.
    """
    payload_data = dict(data) if data else {}
    payload_data.setdefault("verdict", verdict)
    if out_format == "json":
        Envelope.error(
            errors=[{"message": message, "code": code}, *(extra_errors or [])],
            command=command,
            data=payload_data,
            started_at=started_at,
        ).emit()
    else:
        # Soft wrap keeps long output paths intact for copying.
        console.print(_status_text(message, ok=False), soft_wrap=True)
        console.print(_console_text(f"Readiness: {payload_data['verdict']}"))
        if payload_data.get("evidence_dir"):
            console.print(
                _console_text(f"Phase evidence: {payload_data['evidence_dir']}"),
                soft_wrap=True,
            )
    return 1


def _interrupted_publication_message(exc) -> str:
    """Describe outputs an interrupted ABC publication could not restore."""
    lines = [str(exc)]
    for item in exc.unrestored:
        recovery = (
            f"previous copy kept at {item.backup}" if item.backup
            else "no previous copy existed; delete it"
        )
        lines.append(f"  {item.path}: {item.error} ({recovery})")
    return "\n".join(lines)


def _execute_pipeline(
    file,
    pipeline,
    mode,
    forcing="on",
    science_fixes="suggest",
    out_format: str = "table",
    continue_on_error: bool = True,
):
    """Run YAML validation pipeline to validate and generate reports/YAML.

    The validation system uses multiple internal phases:
    - Structure validation: Update YAML structure and detect parameters
    - Scientific validation: Apply scientific checks and adjustments
    - Model validation: Pydantic validation with physics conditionals

    All findings are consolidated into a single report and updated YAML file.

    When ``out_format == "json"`` the function emits the canonical SUEWS
    envelope on stdout (via :func:`_emit_pipeline_result`) instead of the
    legacy text banner; the report file and updated YAML are still
    produced on disk in both modes (gh#1409 follow-up).
    """
    started_at = _now_iso()
    command_str = f"suews validate -p {pipeline} {file} --format {out_format}"
    debug = os.environ.get("SUEWS_DEBUG", "").lower() in ("1", "true", "yes")
    if debug:
        print(f"[DEBUG] _execute_pipeline called", file=sys.stderr)
        print(f"[DEBUG]   file: {file}", file=sys.stderr)
        print(f"[DEBUG]   pipeline: {pipeline}", file=sys.stderr)
        print(f"[DEBUG]   mode: {mode}", file=sys.stderr)
        print(f"[DEBUG]   science_fixes: {science_fixes}", file=sys.stderr)

    # Ensure processor is importable
    if not all([
        _processor_validate_input_file,
        _processor_setup_output_paths,
        _processor_run_phase_a,
        _processor_run_phase_b,
        _processor_run_phase_c,
        _processor_create_final_user_files,
        _processor_copy_report_with_json,
        _processor_move_report_with_json,
        _processor_unlink_report_with_json,
    ]):
        return _emit_pipeline_startup_error(
            "YAML processor is unavailable. Ensure supy.data_model.validation.pipeline is present.",
            out_format=out_format,
            command=command_str,
            started_at=started_at,
            code="yaml_processor_unavailable",
            verdict="incomplete",
        )

    # Validate input and prepare paths
    # The file is read once, here; every later check uses this text.
    entry_text: list[str] = []
    try:
        user_yaml_file = _processor_validate_input_file(file, text_out=entry_text)
    except Exception as e:
        return _emit_pipeline_startup_error(
            str(e),
            out_format=out_format,
            command=command_str,
            started_at=started_at,
            code="invalid_input_file",
            data={"file": str(file)},
        )
    source_text = entry_text[0] if entry_text else None

    (
        ok_experimental,
        restrictions_violated,
        read_error,
        preloaded_user_data,
    ) = _experimental_features_restriction_with_data(
        user_yaml_file, mode, source_text=source_text, declash=pipeline == "ABC"
    )
    policy_issues = []
    policy_rule_evaluations: list[dict] = []

    def _policy_reading(parsed):
        """The document the policy reads, and the clashes the entry reports.

        The unified run judges the policy on the document without the
        duplicates of a value written in two places, as the engine does;
        the legacy staged selectors read the file as written (gh#2671).
        """
        if pipeline != "ABC":
            return parsed, []
        from ..data_model.validation.engine import read_without_spelling_clashes

        return read_without_spelling_clashes(parsed, first_phase=pipeline[0])

    if not ok_experimental:
        if read_error:
            return _emit_pipeline_startup_error(
                read_error,
                out_format=out_format,
                command=command_str,
                started_at=started_at,
                code="yaml_read_failed",
                data={"file": str(user_yaml_file)},
            )
        if continue_on_error:
            from ..data_model.validation.engine import (
                build_experimental_feature_issues,
                build_experimental_feature_record,
            )

            policy_issues = build_experimental_feature_issues(
                _policy_reading(preloaded_user_data)[0], mode=mode, phase=pipeline[0]
            )
            policy_rule_evaluations = [
                build_experimental_feature_record(policy_issues, mode=mode).to_dict()
            ]
        else:
            # The run stops here, so each value written in two places is
            # listed beside the policy error, as the library lists it.
            clash_errors = [
                {
                    "message": issue.message,
                    "code": issue.code,
                    "yaml_path": issue.yaml_path,
                }
                for issue in _policy_reading(preloaded_user_data)[1]
            ]
            if out_format == "json":
                return _emit_pipeline_startup_error(
                    "Configuration contains experimental features restricted in public mode.",
                    out_format=out_format,
                    command=command_str,
                    started_at=started_at,
                    code="experimental_features_restricted",
                    data={
                        "file": str(user_yaml_file),
                        "mode": mode,
                        "restrictions": restrictions_violated,
                    },
                    extra_errors=clash_errors,
                )
            _print_experimental_features_restriction(
                restrictions_violated, clash_errors
            )
            return 1
    elif preloaded_user_data is _PRELOADED_YAML_UNSET:
        # Non-blocking profile (e.g. --mode dev): parse once to emit canonical
        # dev-mode experimental-feature warnings and share the parsed mapping
        # with Phase A. Malformed YAML falls through to Phase A untouched.
        try:
            if source_text is not None:
                dev_parsed = safe_load_yaml(source_text)
            else:
                with open(user_yaml_file, "r", encoding="utf-8") as f:
                    dev_parsed = safe_load_yaml(f)
        except Exception:
            dev_parsed = _PRELOADED_YAML_UNSET
        if dev_parsed is not _PRELOADED_YAML_UNSET:
            from ..data_model.validation.engine import (
                build_experimental_feature_issues,
                build_experimental_feature_record,
            )

            preloaded_user_data = dev_parsed
            policy_issues = build_experimental_feature_issues(
                _policy_reading(dev_parsed)[0], mode=mode, phase=pipeline[0]
            )
            policy_rule_evaluations = [
                build_experimental_feature_record(policy_issues, mode=mode).to_dict()
            ]
    else:
        from ..data_model.validation.engine import build_experimental_feature_record

        policy_rule_evaluations = [
            build_experimental_feature_record([], mode=mode).to_dict()
        ]

    phase_a_preload_kwargs = (
        {"_preloaded_user_data": preloaded_user_data}
        if preloaded_user_data is not _PRELOADED_YAML_UNSET
        else {}
    )

    from ..data_model.validation.engine import validate_for_publication
    from ..data_model.validation.pipeline.orchestrator import (
        ABCOutputError,
        ABCPublicationInterrupted,
        publish_validation_outputs,
        run_pipeline,
    )

    final_yaml_name = (
        f"updated{pipeline}_{Path(user_yaml_file).name}"
        if pipeline in ("A", "B")
        else None
    )
    logger = logging.getLogger("SuPy")
    was_disabled = logger.disabled
    try:
        if out_format == "json":
            # The configured handler may hold the original stdout stream,
            # beyond redirect_stdout. Typed reports carry these diagnostics.
            logger.disabled = True
        # Reports carry the diagnostics. Legacy phase progress must never
        # contaminate the one public JSON envelope on stdout.
        with silent_supy_logger(), redirect_stdout(io.StringIO()):
            if pipeline == "ABC":
                # One in-memory run; the outputs are written once, at the
                # end. Policy findings come from the engine's own check.
                report, document = validate_for_publication(
                    user_yaml_file,
                    mode=mode,
                    forcing=forcing,
                    science_fixes=science_fixes,
                    continue_on_error=continue_on_error,
                    source_text=source_text,
                )
                result = publish_validation_outputs(
                    user_yaml_file,
                    report.phases,
                    document.text if document is not None else None,
                    document.phases if document is not None else (),
                    mode=mode,
                    science_fixes=science_fixes,
                )
            else:
                result = run_pipeline(
                    user_yaml_file,
                    pipeline=pipeline,
                    mode=mode,
                    forcing=forcing,
                    science_fixes=science_fixes,
                    final_yaml_name=final_yaml_name,
                    continue_on_error=continue_on_error,
                    prepend_issues=policy_issues or None,
                    prepend_rule_evaluations=policy_rule_evaluations or None,
                    **phase_a_preload_kwargs,
                )
    except ABCPublicationInterrupted as exc:
        # Name the outputs left inconsistent before the interrupt
        # propagates; Click would otherwise print only "Aborted!".
        logger.disabled = was_disabled
        _emit_pipeline_startup_error(
            _interrupted_publication_message(exc),
            out_format=out_format,
            command=command_str,
            started_at=started_at,
            code="output_publication_interrupted",
            data={
                "file": user_yaml_file,
                "evidence_dir": str(exc.evidence_dir),
                "unrestored_outputs": [
                    {
                        "path": str(item.path),
                        "error": item.error,
                        "backup": str(item.backup) if item.backup else None,
                    }
                    for item in exc.unrestored
                ],
            },
            verdict="incomplete",
        )
        raise
    except ABCOutputError as exc:
        return _emit_pipeline_startup_error(
            str(exc),
            out_format=out_format,
            command=command_str,
            started_at=started_at,
            code="output_write_failed",
            data={"file": user_yaml_file, "evidence_dir": str(exc.evidence_dir)},
            verdict="incomplete",
        )
    except Exception as exc:
        # Keep rollback-failure notes a non-OSError publication failure carries.
        notes = [str(note) for note in getattr(exc, "__notes__", ())]
        return _emit_pipeline_startup_error(
            "; ".join([str(exc), *notes]),
            out_format=out_format,
            command=command_str,
            started_at=started_at,
            code="pipeline_execution_failed",
            data={"file": user_yaml_file},
            verdict="incomplete",
        )
    finally:
        logger.disabled = was_disabled

    return _render_pipeline_result(
        result.phases,
        result.report_path,
        result.yaml_path,
        out_format=out_format,
        command=command_str,
        started_at=started_at,
        evidence_dir=result.evidence_dir,
        cleanup_warning=result.cleanup_warning,
    )


def main():
    """Main entry point."""
    cli()


if __name__ == "__main__":
    main()
