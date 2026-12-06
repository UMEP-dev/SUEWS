"""Where validation reads the configuration and normalises its spellings.

The validator is meant to read a configuration once and normalise it once,
at its entry, and every check is meant to read that one result (gh#2671).
This module turns the distance from that target into lists a test pins,
instead of something each review rediscovers. What it covers, and what not:

- ``test_every_read_and_normaliser_call_is_classified`` scans the validation
  package and the ``validate`` command for calls, by name, of the readers in
  ``READERS``, the parsers in ``PARSERS`` and the normalisers in
  ``NORMALISERS``. It fails on a call site nobody has classified, and on a
  classification whose call site is gone. A read or normalisation under
  another name, or through an alias, is outside what it sees.
- ``test_each_public_route_reaches_only_what_is_pinned`` runs six public
  routes (the library with and without ``write_outputs``, the command in its
  default and ``--mode dev`` forms, and the dry run with and without
  ``--science-fixes apply``) on the sample configuration only. It counts every
  read of the configuration file by reading site and every normaliser call by
  direct caller, and fails when a route reaches a forbidden site or when the
  counts differ from ``REACH`` in either direction. It also pins how each
  route ends (``COMPLETES``), so a route that stops early cannot pass by
  reading less, and that the readability probe reads one byte.
- ``test_a_repeated_read_names_its_issue`` fails when a route reads the
  configuration more than once at one site without an entry in
  ``REPEATED_READS``.

``BYPASS`` and ``REPEATED_READS`` are the debt: each entry names the issue
that removes it. The target is both empty, and normaliser counts of one.
"""

from __future__ import annotations

import ast
import builtins
from collections import Counter
from collections.abc import Iterator
import functools
from importlib.resources import files
from pathlib import Path
import sys

from click.testing import CliRunner
import pytest

from supy.cmd.suews_cli import cli
from supy.data_model.validation import validate_config

pytestmark = [pytest.mark.unit, pytest.mark.cfg, pytest.mark.contract("C-VALID")]

# The source tree this checkout holds, for the static scan. Frames seen at run
# time are matched by their path below the ``supy`` package, wherever the
# package is installed from.
_SRC = Path(__file__).resolve().parents[2] / "src" / "supy"
_SCOPE_PREFIX = "data_model/validation/"
_SCOPE_FILE = "cmd/validate_config.py"
_SAMPLE_DIR = files("supy") / "sample_data"
_FORCING_NAME = "Kc_2012_data_60.txt"

# Calls that read a file's contents.
READERS = frozenset({
    "open",
    "read_text",
    "read_bytes",
    "safe_load",
    "safe_load_yaml",
    "from_yaml",
})
# Parses counted at run time by caller, so that parsing the text twice shows.
PARSERS = frozenset({"safe_load_yaml"})
# Functions that bring spellings or shapes to the current form.
NORMALISERS = frozenset({
    "_normalise_phase_a_compatibility",
    "apply_field_renames",
    "flatten_physics_in_config",
    "fold_kdown_split_constant_direct_fraction",
    "fold_public_physics_key_aliases",
    "fold_stebbs_physics",
    "fold_storage_heat_ohm_inc_qf",
    "get_stebbs_block",
    "handle_renamed_parameters",
    "handle_renamed_parameters_in_parsed_yaml",
    "normalise_config",
    "normalise_hourly_profile_keys_in_raw_config",
    "normalise_ten_minute_profile_keys_in_raw_config",
    "normalise_yaml_renames",
    "prepare_structure_document",
    "rename_keys_recursive",
})

Site = tuple[str, str]  # ("<file relative to supy>:<qualname>", callee)

_V = "data_model/validation/"
_CMD = "cmd/validate_config.py:"

# The entry: what may read or normalise the configuration.
ENTRY: dict[Site, str] = {
    (f"{_V}engine.py:_load_source_in_memory", "read_text"): "the engine's one read",
    (
        f"{_V}engine.py:_load_source_in_memory",
        "safe_load_yaml",
    ): "the engine's one parse",
    (
        f"{_V}normalise.py:normalise_config",
        "normalise_yaml_renames",
    ): "the normalise stage",
    (
        f"{_V}normalise.py:normalise_config",
        "flatten_physics_in_config",
    ): "the normalise stage",
    (
        f"{_V}normalise.py:normalise_config",
        "_normalise_phase_a_compatibility",
    ): "the normalise stage",
    (
        f"{_V}normalise.py:normalise_config",
        "handle_renamed_parameters_in_parsed_yaml",
    ): "the normalise stage",
    (
        f"{_V}normalise.py:normalise_config",
        "normalise_hourly_profile_keys_in_raw_config",
    ): "the normalise stage",
    (
        f"{_V}normalise.py:normalise_config",
        "normalise_ten_minute_profile_keys_in_raw_config",
    ): "the normalise stage",
    (
        f"{_V}pipeline/phase_a.py:_normalise_phase_a_compatibility",
        "normalise_hourly_profile_keys_in_raw_config",
    ): "the normalise stage",
    (
        f"{_V}pipeline/phase_a.py:_normalise_phase_a_compatibility",
        "normalise_ten_minute_profile_keys_in_raw_config",
    ): "the normalise stage",
}

# Opens the file to read one byte, so that a missing or unreadable file gets
# its own message; no check reads that byte.
PROBE: dict[Site, str] = {
    (f"{_V}pipeline/orchestrator.py:validate_input_file", "open"): "readability probe",
}

# Reads of files that are not the configuration (forcing, reference data,
# reports, locks); the runtime check fails if one reads the configuration.
OTHER_FILE: dict[Site, str] = {
    (f"{_V}core/yaml_helpers.py:get_mean_monthly_air_temperature", "open"): "CRU data",
    (f"{_V}pipeline/orchestrator.py:_abc_publication_lock", "open"): "lock file",
    (f"{_V}pipeline/orchestrator.py:_sync_report_json_paths", "read_text"): "report",
    (f"{_V}pipeline/report_writer.py:ValidationReportWriter.read", "open"): "report",
}

# Reads of the configuration by another public API, not a validation route
# (``SUEWSConfig.generate_annotated_yaml``); the runtime check fails if a
# validation route reaches one.
OTHER_API: dict[Site, str] = {
    (
        f"{_V}pipeline/yaml_annotator.py:JsonYamlAnnotator.generate_annotated_file",
        "open",
    ): "annotated YAML",
    (
        f"{_V}pipeline/yaml_annotator.py:JsonYamlAnnotator.generate_annotated_file",
        "safe_load",
    ): "annotated YAML",
}

# The staged path behind the deprecated ``-p A/B/C`` selectors, which read
# and normalise on their own until the selectors are removed at the next
# formal release. They are outside the single-entry contract, and the runtime
# check fails if a public route reaches one.
_STAGED = "staged -p selectors (outside the contract until their removal)"
LEGACY: dict[Site, str] = {
    (
        f"{_V}core/yaml_helpers.py:load_user_yaml_normalised",
        "normalise_hourly_profile_keys_in_raw_config",
    ): _STAGED,
    (
        f"{_V}core/yaml_helpers.py:load_user_yaml_normalised",
        "normalise_ten_minute_profile_keys_in_raw_config",
    ): _STAGED,
    (
        f"{_V}pipeline/document.py:ConfigDocument.from_dict",
        "normalise_hourly_profile_keys_in_raw_config",
    ): _STAGED,
    (
        f"{_V}pipeline/orchestrator.py:run_phase_c",
        "normalise_hourly_profile_keys_in_raw_config",
    ): _STAGED,
    (
        f"{_V}pipeline/orchestrator.py:run_phase_c",
        "normalise_ten_minute_profile_keys_in_raw_config",
    ): _STAGED,
    (
        f"{_V}pipeline/phase_a.py:_load_normalised_standard_data",
        "_normalise_phase_a_compatibility",
    ): _STAGED,
    (f"{_V}pipeline/phase_a.py:_load_normalised_standard_data", "read_bytes"): _STAGED,
    (
        f"{_V}pipeline/phase_a.py:find_extra_parameters",
        "_normalise_phase_a_compatibility",
    ): _STAGED,
    (
        f"{_V}pipeline/phase_a.py:find_extra_parameters_from_schema",
        "_normalise_phase_a_compatibility",
    ): _STAGED,
    (
        f"{_V}pipeline/phase_a.py:find_missing_parameters",
        "_normalise_phase_a_compatibility",
    ): _STAGED,
    (
        f"{_V}pipeline/phase_a.py:find_missing_parameters_from_schema",
        "_normalise_phase_a_compatibility",
    ): _STAGED,
    (
        f"{_V}core/yaml_helpers.py:load_user_yaml_normalised",
        "normalise_yaml_renames",
    ): _STAGED,
    (f"{_V}core/yaml_helpers.py:load_user_yaml_normalised", "open"): _STAGED,
    (f"{_V}core/yaml_helpers.py:load_user_yaml_normalised", "safe_load"): _STAGED,
    (
        f"{_V}pipeline/document.py:ConfigDocument.from_dict",
        "flatten_physics_in_config",
    ): _STAGED,
    (
        f"{_V}pipeline/document.py:ConfigDocument.from_dict",
        "normalise_yaml_renames",
    ): _STAGED,
    (f"{_V}pipeline/document.py:ConfigDocument.from_file", "read_text"): _STAGED,
    (f"{_V}pipeline/document.py:ConfigDocument.from_text", "safe_load_yaml"): _STAGED,
    (f"{_V}pipeline/orchestrator.py:_run_pipeline_staged", "read_text"): _STAGED,
    (f"{_V}pipeline/orchestrator.py:_run_pipeline_staged", "safe_load_yaml"): _STAGED,
    (f"{_V}pipeline/orchestrator.py:copy_yaml_with_standard_header", "open"): _STAGED,
    (f"{_V}pipeline/orchestrator.py:detect_nlayer_from_user_yaml", "open"): _STAGED,
    (
        f"{_V}pipeline/orchestrator.py:detect_nlayer_from_user_yaml",
        "safe_load_yaml",
    ): _STAGED,
    (f"{_V}pipeline/orchestrator.py:main", "flatten_physics_in_config"): _STAGED,
    (f"{_V}pipeline/orchestrator.py:main", "open"): _STAGED,
    (f"{_V}pipeline/orchestrator.py:main", "safe_load_yaml"): _STAGED,
    (f"{_V}pipeline/orchestrator.py:run_phase_a", "open"): _STAGED,
    (
        f"{_V}pipeline/phase_a.py:_load_normalised_standard_data",
        "flatten_physics_in_config",
    ): _STAGED,
    (
        f"{_V}pipeline/phase_a.py:_load_normalised_standard_data",
        "safe_load_yaml",
    ): _STAGED,
    (
        f"{_V}pipeline/phase_a.py:annotate_missing_parameters",
        "flatten_physics_in_config",
    ): _STAGED,
    (f"{_V}pipeline/phase_a.py:annotate_missing_parameters", "open"): _STAGED,
    (
        f"{_V}pipeline/phase_a.py:annotate_missing_parameters",
        "prepare_structure_document",
    ): _STAGED,
    (f"{_V}pipeline/phase_a.py:annotate_missing_parameters", "safe_load_yaml"): _STAGED,
    (
        f"{_V}pipeline/phase_a.py:find_extra_parameters",
        "flatten_physics_in_config",
    ): _STAGED,
    (
        f"{_V}pipeline/phase_a.py:find_extra_parameters_from_schema",
        "flatten_physics_in_config",
    ): _STAGED,
    (
        f"{_V}pipeline/phase_a.py:find_missing_parameters",
        "flatten_physics_in_config",
    ): _STAGED,
    (
        f"{_V}pipeline/phase_a.py:find_missing_parameters_from_schema",
        "flatten_physics_in_config",
    ): _STAGED,
    (f"{_V}pipeline/phase_a.py:validate_forcing_data", "open"): _STAGED,
    (f"{_V}pipeline/phase_a.py:validate_forcing_data", "safe_load_yaml"): _STAGED,
    (f"{_V}pipeline/phase_b.py:_load_phase_b_input", "normalise_config"): _STAGED,
    (f"{_V}pipeline/phase_b.py:_load_phase_b_input", "open"): _STAGED,
    (f"{_V}pipeline/phase_b.py:_load_phase_b_input", "safe_load_yaml"): _STAGED,
    (
        f"{_V}pipeline/phase_b.py:validate_phase_b_inputs",
        "flatten_physics_in_config",
    ): _STAGED,
    (f"{_V}pipeline/phase_b.py:validate_phase_b_inputs", "open"): _STAGED,
    (f"{_V}pipeline/phase_b.py:validate_phase_b_inputs", "safe_load_yaml"): _STAGED,
    (
        f"{_V}pipeline/phase_c.py:convert_pydantic_location_to_gridid_path",
        "open",
    ): _STAGED,
    (
        f"{_V}pipeline/phase_c.py:convert_pydantic_location_to_gridid_path",
        "safe_load_yaml",
    ): _STAGED,
    (f"{_V}pipeline/phase_c.py:generate_phase_c_report", "open"): _STAGED,
    (f"{_V}pipeline/phase_c.py:generate_phase_c_report", "safe_load"): _STAGED,
    (f"{_V}pipeline/phase_c.py:validate_phase_c", "open"): _STAGED,
    (f"{_V}pipeline/phase_c.py:validate_phase_c", "safe_load_yaml"): _STAGED,
}

# The debt: reads and normalisations outside the entry that public routes
# reach today, each with the issue that removes it.
_PHASES = "#2671: a check re-normalises what the entry already normalised"
_READ = "#2671: a second read of the configuration"
_DEV_READ = (
    "#2671: a second read of the configuration in a non-blocking mode (--mode dev)"
)
_NO_MAPPING = "#2671: a check given no mapping reads the file itself"
_RENDER = "#2671: the published document re-derives spellings from the text"
_STEBBS = "#2671: a rule folds STEBBS spellings itself through the raw reader"
_DRY = "#2680: the dry-run file check reads and normalises on its own"
BYPASS: dict[Site, str] = {
    (f"{_CMD}_execute_pipeline", "open"): _DEV_READ,
    (f"{_CMD}_execute_pipeline", "safe_load_yaml"): _DEV_READ,
    (f"{_V}readiness.py:_load_effective_config_forcing", "read_text"): _NO_MAPPING,
    (f"{_V}readiness.py:_load_effective_config_forcing", "safe_load_yaml"): _NO_MAPPING,
    (f"{_V}engine.py:_run_phase_a_in_memory", "normalise_config"): _PHASES,
    (f"{_V}engine.py:_run_phase_b_in_memory", "normalise_config"): _PHASES,
    (f"{_V}pipeline/phase_c.py:validate_phase_c", "normalise_config"): _PHASES,
    (
        f"{_V}pipeline/phase_c.py:collect_critical_physics_issues",
        "normalise_config",
    ): _PHASES,
    (
        f"{_V}pipeline/phase_c.py:collect_critical_physics_issues",
        "flatten_physics_in_config",
    ): _PHASES,
    (
        f"{_V}pipeline/phase_c.py:collect_critical_physics_issues",
        "fold_stebbs_physics",
    ): _PHASES,
    (
        f"{_V}engine.py:_render_consistency_document",
        "normalise_hourly_profile_keys_in_raw_config",
    ): _RENDER,
    (
        f"{_V}engine.py:_render_consistency_document",
        "normalise_ten_minute_profile_keys_in_raw_config",
    ): _RENDER,
    (
        f"{_V}pipeline/phase_a.py:prepare_structure_document",
        "_normalise_phase_a_compatibility",
    ): _RENDER,
    (
        f"{_V}pipeline/phase_a.py:prepare_structure_document",
        "handle_renamed_parameters_in_parsed_yaml",
    ): _RENDER,
    (
        f"{_V}engine.py:_render_structure_document",
        "prepare_structure_document",
    ): _RENDER,
    (
        f"{_V}pipeline/phase_a.py:prepare_structure_document",
        "handle_renamed_parameters",
    ): _RENDER,
    (f"{_V}pipeline/phase_a.py:prepare_structure_document", "safe_load_yaml"): _RENDER,
    (f"{_V}core/yaml_helpers.py:get_stebbsmethod_value", "get_stebbs_block"): _STEBBS,
    (f"{_V}rules/typed_view.py:PhysicsView.stebbs_block", "get_stebbs_block"): _STEBBS,
    (
        f"{_V}pipeline/patches.py:detect_wwr_same_surface_contradictions",
        "get_stebbs_block",
    ): _STEBBS,
    (f"{_V}pipeline/patches.py:plan_rcmethod_patches", "get_stebbs_block"): _STEBBS,
    (
        f"{_V}pipeline/patches.py:plan_setpointmethod_patches",
        "get_stebbs_block",
    ): _STEBBS,
    (
        f"{_V}pipeline/patches.py:plan_stebbsmethod_wwr_patches",
        "get_stebbs_block",
    ): _STEBBS,
    (f"{_CMD}_experimental_features_restriction_with_data", "open"): _READ,
    (f"{_CMD}_experimental_features_restriction_with_data", "safe_load_yaml"): _READ,
    (f"{_V}readiness.py:_resolve_raw_mapping", "read_text"): _DRY,
    (f"{_V}readiness.py:_resolve_raw_mapping", "safe_load_yaml"): _DRY,
    (f"{_CMD}validate_single_file", "open"): _DRY,
    (f"{_CMD}validate_single_file", "safe_load_yaml"): _DRY,
    (f"{_CMD}validate_single_file", "from_yaml"): _DRY,
    (f"{_CMD}validate_single_file", "flatten_physics_in_config"): _DRY,
    (f"{_CMD}_normalise_config_for_current_schema", "normalise_config"): _DRY,
    (f"{_CMD}_normalise_config_for_current_schema", "flatten_physics_in_config"): _DRY,
    (f"{_CMD}_normalise_config_for_current_schema", "fold_stebbs_physics"): _DRY,
    (f"{_CMD}_append_dry_run_engine_errors", "read_text"): _DRY,
    (f"{_CMD}_append_dry_run_engine_errors", "safe_load_yaml"): _DRY,
}

# Routes that read the configuration more than once at one site, and why.
REPEATED_READS: dict[tuple[str, str], str] = {
    (
        "library_write_outputs",
        f"{_V}engine.py:_load_source_in_memory -> read_text",
    ): _RENDER,
    ("dry_run", f"{_CMD}validate_single_file -> open"): _DRY,
}

CLASSIFIED: dict[Site, str] = {
    **ENTRY,
    **PROBE,
    **OTHER_FILE,
    **OTHER_API,
    **LEGACY,
    **BYPASS,
}
# What no public validation route may reach.
FORBIDDEN: dict[Site, str] = {**OTHER_FILE, **OTHER_API, **LEGACY}

ROUTES = (
    "library",
    "library_write_outputs",
    "command",
    "command_dev",
    "dry_run",
    "dry_run_apply",
)

# What each route reaches on the sample configuration, counted: reads of the
# configuration file by reading site, and normaliser calls by direct caller.
# Generated by running the routes and checked by hand; a change in either
# direction fails ``test_each_public_route_reaches_only_what_is_pinned``.
REACH: dict[str, tuple[dict[str, int], dict[str, int]]] = {
    "library": (
        {
            f"{_V}engine.py:_load_source_in_memory -> read_text": 1,
        },
        {
            f"{_V}core/yaml_helpers.py:get_stebbsmethod_value -> get_stebbs_block": 17,
            f"{_V}engine.py:_run_phase_a_in_memory -> normalise_config": 1,
            f"{_V}engine.py:_run_phase_b_in_memory -> normalise_config": 1,
            f"{_V}normalise.py:normalise_config -> _normalise_phase_a_compatibility": 1,
            f"{_V}normalise.py:normalise_config -> flatten_physics_in_config": 4,
            f"{_V}normalise.py:normalise_config -> handle_renamed_parameters_in_parsed_yaml": 1,
            f"{_V}normalise.py:normalise_config -> normalise_hourly_profile_keys_in_raw_config": 3,
            f"{_V}normalise.py:normalise_config -> normalise_ten_minute_profile_keys_in_raw_config": 3,
            f"{_V}normalise.py:normalise_config -> normalise_yaml_renames": 3,
            f"{_V}pipeline/phase_a.py:_normalise_phase_a_compatibility -> normalise_hourly_profile_keys_in_raw_config": 1,
            f"{_V}pipeline/phase_a.py:_normalise_phase_a_compatibility -> normalise_ten_minute_profile_keys_in_raw_config": 1,
            f"{_V}pipeline/phase_c.py:collect_critical_physics_issues -> flatten_physics_in_config": 1,
            f"{_V}pipeline/phase_c.py:collect_critical_physics_issues -> fold_stebbs_physics": 1,
            f"{_V}pipeline/phase_c.py:collect_critical_physics_issues -> normalise_config": 1,
            f"{_V}pipeline/phase_c.py:validate_phase_c -> normalise_config": 1,
            f"{_V}rules/typed_view.py:PhysicsView.stebbs_block -> get_stebbs_block": 2,
        },
    ),
    "library_write_outputs": (
        {
            f"{_V}engine.py:_load_source_in_memory -> read_text": 2,
        },
        {
            f"{_V}core/yaml_helpers.py:get_stebbsmethod_value -> get_stebbs_block": 18,
            f"{_V}engine.py:_render_consistency_document -> normalise_hourly_profile_keys_in_raw_config": 1,
            f"{_V}engine.py:_render_consistency_document -> normalise_ten_minute_profile_keys_in_raw_config": 1,
            f"{_V}engine.py:_render_structure_document -> prepare_structure_document": 1,
            f"{_V}engine.py:_run_phase_a_in_memory -> normalise_config": 1,
            f"{_V}engine.py:_run_phase_b_in_memory -> normalise_config": 1,
            f"{_V}normalise.py:normalise_config -> _normalise_phase_a_compatibility": 1,
            f"{_V}normalise.py:normalise_config -> flatten_physics_in_config": 4,
            f"{_V}normalise.py:normalise_config -> handle_renamed_parameters_in_parsed_yaml": 1,
            f"{_V}normalise.py:normalise_config -> normalise_hourly_profile_keys_in_raw_config": 3,
            f"{_V}normalise.py:normalise_config -> normalise_ten_minute_profile_keys_in_raw_config": 3,
            f"{_V}normalise.py:normalise_config -> normalise_yaml_renames": 3,
            f"{_V}pipeline/phase_a.py:_normalise_phase_a_compatibility -> normalise_hourly_profile_keys_in_raw_config": 2,
            f"{_V}pipeline/phase_a.py:_normalise_phase_a_compatibility -> normalise_ten_minute_profile_keys_in_raw_config": 2,
            f"{_V}pipeline/phase_a.py:prepare_structure_document -> _normalise_phase_a_compatibility": 1,
            f"{_V}pipeline/phase_a.py:prepare_structure_document -> handle_renamed_parameters": 1,
            f"{_V}pipeline/phase_a.py:prepare_structure_document -> handle_renamed_parameters_in_parsed_yaml": 1,
            f"{_V}pipeline/phase_c.py:collect_critical_physics_issues -> flatten_physics_in_config": 1,
            f"{_V}pipeline/phase_c.py:collect_critical_physics_issues -> fold_stebbs_physics": 1,
            f"{_V}pipeline/phase_c.py:collect_critical_physics_issues -> normalise_config": 1,
            f"{_V}pipeline/phase_c.py:validate_phase_c -> normalise_config": 1,
            f"{_V}rules/typed_view.py:PhysicsView.stebbs_block -> get_stebbs_block": 2,
        },
    ),
    "command": (
        {
            f"{_V}pipeline/orchestrator.py:validate_input_file -> open": 1,
            f"{_CMD}_experimental_features_restriction_with_data -> open": 1,
            f"{_V}engine.py:_load_source_in_memory -> read_text": 1,
        },
        {
            f"{_V}core/yaml_helpers.py:get_stebbsmethod_value -> get_stebbs_block": 18,
            f"{_V}engine.py:_render_consistency_document -> normalise_hourly_profile_keys_in_raw_config": 1,
            f"{_V}engine.py:_render_consistency_document -> normalise_ten_minute_profile_keys_in_raw_config": 1,
            f"{_V}engine.py:_render_structure_document -> prepare_structure_document": 1,
            f"{_V}engine.py:_run_phase_a_in_memory -> normalise_config": 1,
            f"{_V}engine.py:_run_phase_b_in_memory -> normalise_config": 1,
            f"{_V}normalise.py:normalise_config -> _normalise_phase_a_compatibility": 1,
            f"{_V}normalise.py:normalise_config -> flatten_physics_in_config": 4,
            f"{_V}normalise.py:normalise_config -> handle_renamed_parameters_in_parsed_yaml": 1,
            f"{_V}normalise.py:normalise_config -> normalise_hourly_profile_keys_in_raw_config": 3,
            f"{_V}normalise.py:normalise_config -> normalise_ten_minute_profile_keys_in_raw_config": 3,
            f"{_V}normalise.py:normalise_config -> normalise_yaml_renames": 3,
            f"{_V}pipeline/phase_a.py:_normalise_phase_a_compatibility -> normalise_hourly_profile_keys_in_raw_config": 2,
            f"{_V}pipeline/phase_a.py:_normalise_phase_a_compatibility -> normalise_ten_minute_profile_keys_in_raw_config": 2,
            f"{_V}pipeline/phase_a.py:prepare_structure_document -> _normalise_phase_a_compatibility": 1,
            f"{_V}pipeline/phase_a.py:prepare_structure_document -> handle_renamed_parameters": 1,
            f"{_V}pipeline/phase_a.py:prepare_structure_document -> handle_renamed_parameters_in_parsed_yaml": 1,
            f"{_V}pipeline/phase_c.py:collect_critical_physics_issues -> flatten_physics_in_config": 1,
            f"{_V}pipeline/phase_c.py:collect_critical_physics_issues -> fold_stebbs_physics": 1,
            f"{_V}pipeline/phase_c.py:collect_critical_physics_issues -> normalise_config": 1,
            f"{_V}pipeline/phase_c.py:validate_phase_c -> normalise_config": 1,
            f"{_V}rules/typed_view.py:PhysicsView.stebbs_block -> get_stebbs_block": 2,
        },
    ),
    "command_dev": (
        {
            f"{_V}pipeline/orchestrator.py:validate_input_file -> open": 1,
            f"{_CMD}_execute_pipeline -> open": 1,
            f"{_V}engine.py:_load_source_in_memory -> read_text": 1,
        },
        {
            f"{_V}core/yaml_helpers.py:get_stebbsmethod_value -> get_stebbs_block": 18,
            f"{_V}engine.py:_render_consistency_document -> normalise_hourly_profile_keys_in_raw_config": 1,
            f"{_V}engine.py:_render_consistency_document -> normalise_ten_minute_profile_keys_in_raw_config": 1,
            f"{_V}engine.py:_render_structure_document -> prepare_structure_document": 1,
            f"{_V}engine.py:_run_phase_a_in_memory -> normalise_config": 1,
            f"{_V}engine.py:_run_phase_b_in_memory -> normalise_config": 1,
            f"{_V}normalise.py:normalise_config -> _normalise_phase_a_compatibility": 1,
            f"{_V}normalise.py:normalise_config -> flatten_physics_in_config": 4,
            f"{_V}normalise.py:normalise_config -> handle_renamed_parameters_in_parsed_yaml": 1,
            f"{_V}normalise.py:normalise_config -> normalise_hourly_profile_keys_in_raw_config": 3,
            f"{_V}normalise.py:normalise_config -> normalise_ten_minute_profile_keys_in_raw_config": 3,
            f"{_V}normalise.py:normalise_config -> normalise_yaml_renames": 3,
            f"{_V}pipeline/phase_a.py:_normalise_phase_a_compatibility -> normalise_hourly_profile_keys_in_raw_config": 2,
            f"{_V}pipeline/phase_a.py:_normalise_phase_a_compatibility -> normalise_ten_minute_profile_keys_in_raw_config": 2,
            f"{_V}pipeline/phase_a.py:prepare_structure_document -> _normalise_phase_a_compatibility": 1,
            f"{_V}pipeline/phase_a.py:prepare_structure_document -> handle_renamed_parameters": 1,
            f"{_V}pipeline/phase_a.py:prepare_structure_document -> handle_renamed_parameters_in_parsed_yaml": 1,
            f"{_V}pipeline/phase_c.py:collect_critical_physics_issues -> flatten_physics_in_config": 1,
            f"{_V}pipeline/phase_c.py:collect_critical_physics_issues -> fold_stebbs_physics": 1,
            f"{_V}pipeline/phase_c.py:collect_critical_physics_issues -> normalise_config": 1,
            f"{_V}pipeline/phase_c.py:validate_phase_c -> normalise_config": 1,
            f"{_V}rules/typed_view.py:PhysicsView.stebbs_block -> get_stebbs_block": 2,
        },
    ),
    "dry_run": (
        {
            f"{_CMD}validate_single_file -> open": 2,
            f"{_V}engine.py:_load_source_in_memory -> read_text": 1,
            f"{_V}readiness.py:_resolve_raw_mapping -> read_text": 1,
        },
        {
            f"{_CMD}_normalise_config_for_current_schema -> flatten_physics_in_config": 1,
            f"{_CMD}_normalise_config_for_current_schema -> fold_stebbs_physics": 1,
            f"{_CMD}_normalise_config_for_current_schema -> normalise_config": 1,
            f"{_CMD}validate_single_file -> flatten_physics_in_config": 1,
            f"{_V}core/yaml_helpers.py:get_stebbsmethod_value -> get_stebbs_block": 17,
            f"{_V}engine.py:_run_phase_a_in_memory -> normalise_config": 1,
            f"{_V}engine.py:_run_phase_b_in_memory -> normalise_config": 1,
            f"{_V}normalise.py:normalise_config -> _normalise_phase_a_compatibility": 1,
            f"{_V}normalise.py:normalise_config -> flatten_physics_in_config": 4,
            f"{_V}normalise.py:normalise_config -> handle_renamed_parameters_in_parsed_yaml": 1,
            f"{_V}normalise.py:normalise_config -> normalise_hourly_profile_keys_in_raw_config": 3,
            f"{_V}normalise.py:normalise_config -> normalise_ten_minute_profile_keys_in_raw_config": 3,
            f"{_V}normalise.py:normalise_config -> normalise_yaml_renames": 3,
            f"{_V}pipeline/phase_a.py:_normalise_phase_a_compatibility -> normalise_hourly_profile_keys_in_raw_config": 1,
            f"{_V}pipeline/phase_a.py:_normalise_phase_a_compatibility -> normalise_ten_minute_profile_keys_in_raw_config": 1,
            f"{_V}pipeline/phase_c.py:collect_critical_physics_issues -> flatten_physics_in_config": 1,
            f"{_V}pipeline/phase_c.py:collect_critical_physics_issues -> fold_stebbs_physics": 1,
            f"{_V}pipeline/phase_c.py:collect_critical_physics_issues -> normalise_config": 1,
            f"{_V}rules/typed_view.py:PhysicsView.stebbs_block -> get_stebbs_block": 2,
        },
    ),
    "dry_run_apply": (
        {
            f"{_CMD}validate_single_file -> open": 1,
            f"{_V}engine.py:_load_source_in_memory -> read_text": 1,
        },
        {
            f"{_CMD}validate_single_file -> flatten_physics_in_config": 1,
            f"{_V}core/yaml_helpers.py:get_stebbsmethod_value -> get_stebbs_block": 35,
            f"{_V}engine.py:_run_phase_a_in_memory -> normalise_config": 1,
            f"{_V}engine.py:_run_phase_b_in_memory -> normalise_config": 1,
            f"{_V}normalise.py:normalise_config -> _normalise_phase_a_compatibility": 1,
            f"{_V}normalise.py:normalise_config -> flatten_physics_in_config": 5,
            f"{_V}normalise.py:normalise_config -> handle_renamed_parameters_in_parsed_yaml": 1,
            f"{_V}normalise.py:normalise_config -> normalise_hourly_profile_keys_in_raw_config": 4,
            f"{_V}normalise.py:normalise_config -> normalise_ten_minute_profile_keys_in_raw_config": 4,
            f"{_V}normalise.py:normalise_config -> normalise_yaml_renames": 4,
            f"{_V}pipeline/phase_a.py:_normalise_phase_a_compatibility -> normalise_hourly_profile_keys_in_raw_config": 1,
            f"{_V}pipeline/phase_a.py:_normalise_phase_a_compatibility -> normalise_ten_minute_profile_keys_in_raw_config": 1,
            f"{_V}pipeline/phase_c.py:collect_critical_physics_issues -> flatten_physics_in_config": 2,
            f"{_V}pipeline/phase_c.py:collect_critical_physics_issues -> fold_stebbs_physics": 2,
            f"{_V}pipeline/phase_c.py:collect_critical_physics_issues -> normalise_config": 2,
            f"{_V}pipeline/phase_c.py:validate_phase_c -> normalise_config": 1,
            f"{_V}rules/typed_view.py:PhysicsView.stebbs_block -> get_stebbs_block": 4,
        },
    ),
}

# How each route ends on the sample configuration: a route that stops early
# would otherwise read and normalise less and pass.
COMPLETES: dict[str, str] = {
    "library": "run_ready []",
    "library_write_outputs": "run_ready ['updated_config.yml']",
    "command": "exit 0",
    "command_dev": "exit 0",
    "dry_run": "exit 0",
    "dry_run_apply": "exit 0",
}


def _below_package(filename: str) -> str | None:
    """*filename* relative to the ``supy`` package, or None outside it."""
    posix = Path(filename).resolve().as_posix()
    if "/supy/" not in posix:
        return None
    return posix.rsplit("/supy/", 1)[1]


def _in_scope(filename: str) -> bool:
    relative = _below_package(filename)
    return relative is not None and (
        relative.startswith(_SCOPE_PREFIX) or relative == _SCOPE_FILE
    )


def _where(path: Path, qualname: str) -> str:
    return f"{_below_package(str(path))}:{qualname}"


def _scope_files() -> Iterator[Path]:
    yield from sorted((_SRC / _SCOPE_PREFIX).rglob("*.py"))
    yield _SRC / _SCOPE_FILE


def _callee(node: ast.Call) -> str | None:
    if isinstance(node.func, ast.Name):
        return node.func.id
    if isinstance(node.func, ast.Attribute):
        return node.func.attr
    return None


def _reads_contents(node: ast.Call) -> bool:
    """Whether an ``open`` call opens a file it can read.

    ``open(path, mode)`` takes the mode second; ``path.open(mode)`` first.
    A mode that is not a literal counts as a read.
    """
    position = 1 if isinstance(node.func, ast.Name) else 0
    mode: object = "r"
    if len(node.args) > position:
        argument = node.args[position]
        mode = argument.value if isinstance(argument, ast.Constant) else None
    for keyword in node.keywords:
        if keyword.arg == "mode":
            value = keyword.value
            mode = value.value if isinstance(value, ast.Constant) else None
    if not isinstance(mode, str):
        return True
    return "r" in mode or "+" in mode


class _CallSites(ast.NodeVisitor):
    """Collects read and normaliser call sites in one module."""

    def __init__(self, path: Path) -> None:
        self.path = path
        self.scope: list[str] = []
        self.sites: set[Site] = set()
        self.aliases: list[str] = []

    def _enter(self, node) -> None:
        self.scope.append(node.name)
        self.generic_visit(node)
        self.scope.pop()

    visit_FunctionDef = visit_AsyncFunctionDef = visit_ClassDef = _enter

    def visit_ImportFrom(self, node: ast.ImportFrom) -> None:
        for alias in node.names:
            if alias.name in NORMALISERS and alias.asname not in {None, alias.name}:
                self.aliases.append(f"{self.path.name}: {alias.name} as {alias.asname}")

    def visit_Call(self, node: ast.Call) -> None:
        name = _callee(node)
        if name in NORMALISERS or (
            name in READERS and (name != "open" or _reads_contents(node))
        ):
            where = _where(self.path, ".".join(self.scope) or "<module>")
            self.sites.add((where, name))
        self.generic_visit(node)


def _static_sites() -> tuple[set[Site], list[str]]:
    """Every read or normaliser call site in the validation code.

    Also returns each import that renames a normaliser, which the name-based
    scan and the runtime recorder would both miss.
    """
    sites: set[Site] = set()
    aliases: list[str] = []
    for path in _scope_files():
        visitor = _CallSites(path)
        visitor.visit(ast.parse(path.read_text(encoding="utf-8")))
        sites |= visitor.sites
        aliases += visitor.aliases
    return sites, aliases


def test_every_read_and_normaliser_call_is_classified() -> None:
    """A new read or normaliser call needs a decision; a stale entry is removed."""
    sites, aliases = _static_sites()

    assert aliases == [], "import normalisers under their own name"
    unclassified = sorted(sites - set(CLASSIFIED))
    assert unclassified == [], (
        "classify each new call site as ENTRY, PROBE, OTHER_FILE, OTHER_API, "
        "LEGACY or "
        f"BYPASS (with its issue): {unclassified}"
    )
    stale = sorted(set(CLASSIFIED) - sites)
    assert stale == [], f"remove classifications whose call site is gone: {stale}"
    overlaps = [
        site
        for site in CLASSIFIED
        if sum(
            site in group
            for group in (ENTRY, PROBE, OTHER_FILE, OTHER_API, LEGACY, BYPASS)
        )
        > 1
    ]
    assert overlaps == []


class _Recorder:
    """Records reads of one file and normaliser calls from validation code."""

    def __init__(self, config: Path) -> None:
        self.config = config.resolve()
        self.reads: Counter[str] = Counter()
        self.calls: Counter[str] = Counter()
        self.probe_sizes: list[int | None] = []

    @staticmethod
    def _caller(depth: int, *, nearest: bool) -> str | None:
        """The validation-code frame *depth* frames up (0 is this one).

        With *nearest*, walk further up to the nearest validation-code frame
        (a read inside a library the validation code called).
        """
        frame = sys._getframe(depth)
        while frame is not None:
            if _in_scope(frame.f_code.co_filename):
                return _where(Path(frame.f_code.co_filename), frame.f_code.co_qualname)
            if not nearest:
                return None
            frame = frame.f_back
        return "<outside validation code>"

    def is_config(self, target: object) -> bool:
        return isinstance(target, (str, Path)) and Path(target).resolve() == self.config

    def read(self, kind: str, target: object) -> str | None:
        """Count a read of the configuration; return the reading site."""
        if not self.is_config(target):
            return None
        site = f"{self._caller(3, nearest=True)} -> {kind}"
        self.reads[site] += 1
        return site

    def wrap(self, function):
        @functools.wraps(function)
        def recorded(*args, **kwargs):
            caller = self._caller(2, nearest=False)
            if caller is not None:
                self.calls[f"{caller} -> {function.__name__}"] += 1
            return function(*args, **kwargs)

        return recorded


class _SizedHandle:
    """A file handle that records the size of every ``read``."""

    def __init__(self, handle, sizes: list) -> None:
        self._handle = handle
        self._sizes = sizes

    def read(self, size=-1, /):
        self._sizes.append(size)
        return self._handle.read(size)

    def __enter__(self):
        self._handle.__enter__()
        return self

    def __exit__(self, *exc):
        return self._handle.__exit__(*exc)

    def __getattr__(self, name):
        return getattr(self._handle, name)


def _install(monkeypatch: pytest.MonkeyPatch, recorder: _Recorder) -> None:
    """Route every reference to a normaliser, and every file read, through it."""
    modules = [m for n, m in list(sys.modules.items()) if n.startswith("supy") and m]
    originals = {}
    for module in modules:
        for name in NORMALISERS | PARSERS:
            function = getattr(module, name, None)
            if callable(function) and getattr(function, "__name__", None) == name:
                originals.setdefault(id(function), function)
    wrapped = {key: recorder.wrap(function) for key, function in originals.items()}
    for module in modules:
        for name in NORMALISERS | PARSERS:
            function = getattr(module, name, None)
            if function is not None and id(function) in wrapped:
                monkeypatch.setattr(module, name, wrapped[id(function)])

    builtin_open = builtins.open
    read_text = Path.read_text
    read_bytes = Path.read_bytes
    probe = f"{next(iter(PROBE))[0]} -> open"

    def recorded_open(file, mode="r", *args, **kwargs):
        site = recorder.read("open", file) if ("r" in mode or "+" in mode) else None
        handle = builtin_open(file, mode, *args, **kwargs)
        if site == probe:
            # The probe may read one byte; record each read's size.
            return _SizedHandle(handle, recorder.probe_sizes)
        return handle

    def recorded_read_text(self, *args, **kwargs):
        recorder.read("read_text", self)
        return read_text(self, *args, **kwargs)

    def recorded_read_bytes(self, *args, **kwargs):
        recorder.read("read_bytes", self)
        return read_bytes(self, *args, **kwargs)

    monkeypatch.setattr(builtins, "open", recorded_open)
    monkeypatch.setattr(Path, "read_text", recorded_read_text)
    monkeypatch.setattr(Path, "read_bytes", recorded_read_bytes)


def _run(route: str, path: Path) -> str:
    """Run *route* on *path*; return what shows it ran to the end."""
    if route.startswith("library"):
        write = route == "library_write_outputs"
        report = validate_config(path, forcing="on", write_outputs=write)
        published = sorted(p.name for p in path.parent.glob("updated_*"))
        return f"{report.verdict} {published}"
    args = ["validate", str(path), "--forcing", "on", "--format", "json"]
    if route == "command_dev":
        args += ["--mode", "dev"]
    elif route == "dry_run":
        args.append("--dry-run")
    elif route == "dry_run_apply":
        args += ["--dry-run", "--science-fixes", "apply"]
    result = CliRunner().invoke(cli, args)
    if result.exception is not None and not isinstance(result.exception, SystemExit):
        raise result.exception
    return f"exit {result.exit_code}"


@pytest.mark.parametrize("route", ROUTES)
def test_each_public_route_reaches_only_what_is_pinned(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch, route: str
) -> None:
    """What a route reads and normalises outside the entry is the pinned debt."""
    (tmp_path / _FORCING_NAME).write_bytes((_SAMPLE_DIR / _FORCING_NAME).read_bytes())
    path = tmp_path / "config.yml"
    path.write_text((_SAMPLE_DIR / "sample_config.yml").read_text("utf-8"), "utf-8")
    recorder = _Recorder(path)
    _install(monkeypatch, recorder)

    completion = _run(route, path)
    monkeypatch.undo()

    assert completion == COMPLETES[route]
    reached = {
        tuple(entry.split(" -> ")) for entry in [*recorder.reads, *recorder.calls]
    }
    forbidden = sorted(" -> ".join(site) for site in reached if site in FORBIDDEN)
    assert forbidden == [], f"a public route reaches a forbidden call site: {forbidden}"
    unknown = sorted(" -> ".join(site) for site in reached if site not in CLASSIFIED)
    assert unknown == [], f"unclassified call sites reached: {unknown}"

    reads, calls = REACH[route]
    assert dict(recorder.reads) == reads
    assert dict(recorder.calls) == calls
    # The readability probe reads at most one byte of the configuration.
    probed = any(entry.split(" -> ")[0] == site for entry in reads for site, _ in PROBE)
    assert recorder.probe_sizes == ([1] if probed else [])


def test_the_pinned_reach_names_only_entry_probe_and_bypass_sites() -> None:
    """``REACH`` lists nothing the classification forbids a route to reach."""
    allowed = {**ENTRY, **PROBE, **BYPASS}
    for reads, calls in REACH.values():
        for entry in [*reads, *calls]:
            site, callee = entry.split(" -> ")
            assert (site, callee) in allowed, entry


def test_a_repeated_read_names_its_issue() -> None:
    """A route reads the configuration once per site, unless the debt says why not."""
    repeated = {
        (route, site): count
        for route, (reads, _) in REACH.items()
        for site, count in reads.items()
        if count > 1
    }
    assert set(repeated) == set(REPEATED_READS)
