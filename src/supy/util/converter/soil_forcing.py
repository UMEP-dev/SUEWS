"""Transactional conversion of a configuration together with its forcing.

Covers the two forcing columns whose meaning changed between releases:
observed soil moisture (``xsmd``) and observed water use (``Wuh``). The YAML
upgrade owner supplies migration handlers; this module owns the paired
file operation. No numerical simulation or reference refresh is performed.
"""

# Optional annotations retain the supported Python 3.9 API spelling.
# ruff: file-ignore[non-pep604-annotation-optional]

from copy import deepcopy
from dataclasses import dataclass, field
from hashlib import sha256
import json
import os
from pathlib import Path
import re
import tempfile
from typing import Optional
import warnings

import click
import numpy as np
import pandas as pd
from pydantic import ValidationError
import yaml

from supy.data_model.core.field_names import spellings_of

from ...data_model.core._yaml_io import is_graph_refusal
from ...data_model.core.config import SUEWSConfig, _predates_observed_soil_layers
from .._forcing import (
    SOIL_CONTRACT_CONFLICT,
    convert_observed_soil_moisture,
    soil_moisture_to_content,
)
from .water_use_forcing import (
    WaterUseDepths,
    convert_water_use_table,
    depths_from_document,
    depths_from_state,
    state_observes_water_use,
)
from .yaml_upgrade import (
    CURRENT_SCHEMA_VERSION,
    SoilMigrationContext,
    YamlUpgradeError,
    _load_detached,
    _migrate_resolved_document,
    _same_file,
    _soil_method,
    _soil_raw,
    collect_profile_advisories,
    is_invalid_yaml_error,
    observes_water_use,
    reads_water_use_volume,
    resolve_document_schema,
)

SOURCE_CONTRACTS = ("1.0.0", "1.1.0", "1.2.0", "2.0.0")
LEGACY_UNITS = {1: "m3 m-3", 2: "kg kg-1"}
# Water-equivalent mm is layer content already; only unattributed xsmd may use it.
MODELLED_XSMD_UNITS = ("m3 m-3", "kg kg-1", "mm")
CONFLICT = SOIL_CONTRACT_CONFLICT
RETIRED = "Sensor saturation capacity is retired; deficit now uses the configured model soil-store capacity"
COLUMNS = [
    "iy",
    "id",
    "it",
    "imin",
    "qn",
    "qh",
    "qe",
    "qs",
    "qf",
    "U",
    "RH",
    "Tair",
    "pres",
    "rain",
    "kdown",
    "snow",
    "ldown",
    "fcld",
    "wuh",
    "sm",
    "lai",
    "kdiff",
    "kdir",
    "wdir",
]


def _read_table(
    text: str, source_contract: Optional[str], *, soil_required: bool = True
):
    """Retain every token and separator outside the converted columns."""
    lines = text.splitlines(keepends=True)
    nonempty = [i for i, line in enumerate(lines) if line.strip()]
    if not nonempty:
        raise YamlUpgradeError("Forcing table is empty.")
    first = nonempty[0]
    header = lines[first].split()
    named = bool({"iy", "id", "it", "imin", "sm", "xsmd"} & set(header))
    if source_contract not in {None, *SOURCE_CONTRACTS}:
        raise YamlUpgradeError(
            f"Unsupported --source-contract {source_contract}; select "
            + ", ".join(SOURCE_CONTRACTS[:-1])
            + f" or {SOURCE_CONTRACTS[-1]}."
        )
    if not named:
        if source_contract is None:
            raise YamlUpgradeError(
                "Positional forcing (no header row) requires an explicit "
                "--source-contract; units are never inferred."
            )
        header = COLUMNS.copy()
        if source_contract.startswith("1."):
            header[19] = "xsmd"
    if "sm" in header and "xsmd" in header:
        raise YamlUpgradeError(CONFLICT)
    soil = next((name for name in ("sm", "xsmd") if name in header), None)
    if len(header) != len(set(header)) or (soil_required and soil is None):
        raise YamlUpgradeError(
            "Forcing requires exactly one named sm or legacy xsmd column."
        )
    if source_contract and soil and (("sm" in header) != (source_contract == "2.0.0")):
        expected = "sm" if source_contract == "2.0.0" else "xsmd"
        found = "sm" if "sm" in header else "xsmd"
        raise YamlUpgradeError(
            f"--source-contract {source_contract} expects a {expected} column but "
            f"the forcing has {found}; omit --source-contract for a file with a "
            "header row, or select the contract the file was written for."
        )
    rows = nonempty[1:] if named else nonempty
    tokens = [lines[i].split() for i in rows]
    if not tokens or any(len(row) != len(header) for row in tokens):
        raise YamlUpgradeError("Forcing rows must match the declared column count.")
    frame = pd.DataFrame(tokens, columns=header)
    if not {"iy", "id", "it", "imin"}.issubset(frame.columns):
        raise YamlUpgradeError("Forcing requires time columns iy, id, it and imin.")
    # Only the time and soil fields belong to this conversion. Extra columns
    # may carry textual quality flags and must survive without interpretation.
    for name in filter(None, ("iy", "id", "it", "imin", soil)):
        frame[name] = pd.to_numeric(
            frame[name].replace(["NaN", "nan", "NAN"], np.nan), errors="raise"
        )
    frame.index = (
        pd.to_datetime(frame.iy.astype(int).astype(str), format="%Y")
        + pd.to_timedelta(frame.id - 1, unit="D")
        + pd.to_timedelta(frame.it, unit="h")
        + pd.to_timedelta(frame.imin, unit="m")
    )
    if not frame.index.is_unique or not frame.index.is_monotonic_increasing:
        raise YamlUpgradeError("Forcing timestamps must be unique and increasing.")
    return lines, first if named else None, rows, header, frame


def _strict_validate(cfg):
    """Validate exactly as the loader does, with extra keys forbidden.

    The loader's raw-input preparation supplies the ``_yaml_raw`` snapshot
    that its site-completeness checks need; without it a converted YAML the
    loader rejects (for example a missing conductance parameter) would pass.
    """
    # Both calls follow migrate_document's scan of the authored spellings.
    prepared, _ = SUEWSConfig._prepare_raw_input(cfg, _entry_prepared=True)
    return SUEWSConfig._validate_raw_mapping(prepared)


def _plain_validation_message(exc: ValidationError) -> str:
    """One line per problem, without pydantic input dumps or documentation URLs."""
    lines = []
    for error in exc.errors():
        message = str(error.get("msg", "")).removeprefix("Value error, ")
        location = ".".join(str(part) for part in error.get("loc", ()))
        lines.append(f"{location}: {message}" if location else message)
    return "Converted configuration is not valid: " + "; ".join(lines)


def _replace_token(line, column, replacement):
    tokens = list(re.finditer(r"\S+", line))
    match = tokens[column]
    return line[: match.start()] + replacement + line[match.end() :]


def _conversion_parameters(cfg, method, source_unit, layer_top, layer_depth):
    """Resolve explicit geometry and legacy fine-earth metadata at every site."""
    if layer_top is None or layer_depth is None:
        missing = " and ".join(
            flag
            for flag, value in (("--layer-top", layer_top), ("--layer-depth", layer_depth))
            if value is None
        )
        raise YamlUpgradeError(
            f"Observed soil-moisture conversion needs the represented soil layer: "
            f"{missing} not given. Pass --layer-top 0 and --layer-depth <metres>, "
            "the soil_depth of the land-cover surfaces converted to m."
        )
    parameters = []
    for site in cfg.get("sites", []):
        old = site.get("properties", {}).get("soil_observation", {})
        if "layer_top" in old or "layer_depth" in old:
            raise YamlUpgradeError(CONFLICT)
        fraction = float(_soil_raw(old.get("soil_not_rocks", 1)))
        density = old.get("bulk_density")
        density = None if density is None else float(_soil_raw(density)) * 1000
        parameters.append({
            "source_unit": source_unit,
            "layer_top": layer_top,
            "layer_depth": layer_depth,
            "soil_not_rocks": fraction,
            "bulk_density": density,
            "volume_basis": "fine_earth",
        })
    if not parameters:
        raise YamlUpgradeError("Soil conversion requires at least one configured site.")
    # One external series cannot describe different fine-earth conversion factors.
    relevant = ("layer_top", "layer_depth", "soil_not_rocks") + (
        ("bulk_density",) if method == 2 else ()
    )
    if any(any(p[k] != parameters[0][k] for k in relevant) for p in parameters[1:]):
        raise YamlUpgradeError(
            "Shared forcing requires matching legacy soil conversion metadata; run incompatible grids separately."
        )
    return parameters


# The paired contract branches are kept together to make refusal order explicit.
def _raw_physics(cfg) -> dict:
    """Return ``model.physics`` of a raw document, refusing a non-mapping node.

    A YAML ``model: null`` (or any other non-mapping where a section belongs)
    is a conversion error, reported like the other refusals, not a crash.
    """
    node = cfg
    sections = (("the configuration", None), ("model", "model"), ("model.physics", "physics"))
    for where, key in sections:
        if key is not None:
            node = node.get(key, {})
        if not isinstance(node, dict):
            raise YamlUpgradeError(
                f"{where} must be a mapping, not {type(node).__name__} "
                f"({node!r}); the soil selector cannot be read."
            )
    return node


def _soil_selector_names(physics):
    """Refuse mixed soil selectors before either inference or conversion."""
    names = [key for key in spellings_of("ModelPhysics", "soil_moisture") if key in physics]
    if len(names) > 1:
        raise YamlUpgradeError(CONFLICT)
    return names


def _prepare(  # ruff: ignore[too-many-statements]
    cfg,
    text,
    *,
    forcing_sha256,
    source_schema,
    source_contract,
    source_unit,
    layer_top,
    layer_depth,
    legacy_depth_is_thickness,
    drop_legacy,
    table_depths=None,
):
    """Migrate a configuration and rewrite its forcing text.

    ``source_schema`` is None for a configuration built from tables or an older
    df_state. It is in the current layout already, so only its forcing changes;
    ``table_depths`` then holds the ``Wuh`` depths if water use is observed.
    """
    # The migration owner checks the document (one spelling per field) before
    # anything reads it; the soil decisions below read the checked document
    # and give the handlers their context.
    lines = frame = names = method = original_method = None
    legacy, changes, parameters, context = False, [], [], None
    from_tables = source_schema is None
    water_use = water_use_warnings = None

    def plan(checked_cfg):  # ruff: ignore[too-many-branches, too-many-locals, too-many-statements]
        nonlocal lines, frame, names, method, original_method, source_unit
        nonlocal legacy, changes, parameters, context, water_use, water_use_warnings
        physics = _raw_physics(checked_cfg)
        if from_tables:
            water_use = table_depths
        elif reads_water_use_volume(source_schema) and observes_water_use(checked_cfg):
            water_use = depths_from_document(checked_cfg)
        names = _soil_selector_names(physics)
        method = _soil_method(physics[names[0]]) if names else 0
        table = _read_table(
            text, source_contract, soil_required=water_use is None or method != 0
        )
        changes, context, parameters, water_use_warnings = [], None, [], []
        if water_use is not None:
            table, changes, water_use_warnings = convert_water_use_table(
                table, water_use, _replace_token
            )
        lines, header_line, rows, header, frame = table
        canonical = not from_tables and not _predates_observed_soil_layers(source_schema)
        legacy = "xsmd" in header
        original_method = method
        if drop_legacy and (method != 0 or not legacy):
            raise YamlUpgradeError(
                "--drop-legacy is only available for legacy xsmd forcing paired with "
                "modelled soil moisture (method 0)."
            )
        if legacy:
            if canonical:
                raise YamlUpgradeError(CONFLICT)
            expected_unit = LEGACY_UNITS.get(method)
            if method == "observed":
                if source_unit not in set(LEGACY_UNITS.values()):
                    given = (
                        "no --source-unit was given"
                        if source_unit is None
                        else f"--source-unit {source_unit} is not a legacy observation unit"
                    )
                    raise YamlUpgradeError(
                        "The ambiguous observed selector does not say whether xsmd is "
                        f"volumetric or gravimetric and {given}: pass "
                        "--source-unit 'm3 m-3' (volumetric) or --source-unit 'kg kg-1' "
                        "(gravimetric)."
                    )
                method = 1 if source_unit == "m3 m-3" else 2
                expected_unit = source_unit
            if expected_unit and source_unit not in {None, expected_unit}:
                raise YamlUpgradeError(
                    f"--source-unit {source_unit} conflicts with the legacy soil-moisture "
                    f"method {method}, whose xsmd unit is {expected_unit}; omit "
                    "--source-unit or correct the method in the YAML."
                )
            source_unit = source_unit or expected_unit
            values = frame["xsmd"]
            present = values.notna() & values.ne(-999)
            if method == 0 and drop_legacy:
                converted = pd.Series(np.nan, index=frame.index)
                changes.append(
                    "Archived non-missing legacy xsmd without unit provenance; values replaced by -999 by explicit request"
                )
            elif method == 0 and not present.any():
                converted = values.copy()
            else:
                if source_unit not in MODELLED_XSMD_UNITS:
                    given = (
                        "" if source_unit is None
                        else f" (--source-unit {source_unit} does not apply to xsmd)"
                    )
                    raise YamlUpgradeError(
                        "The YAML uses modelled soil moisture but the forcing carries "
                        f"xsmd values{given}; modelled xsmd values require an explicit "
                        "unit or archival drop: pass --source-unit 'm3 m-3', 'kg kg-1' "
                        "or mm to convert them, or --drop-legacy to replace them with -999."
                    )
                parameters = _conversion_parameters(
                    checked_cfg, method, source_unit, layer_top, layer_depth
                )
                converted = soil_moisture_to_content(values, **parameters[0])
            column = header.index("xsmd")
            for n, row in enumerate(rows):
                if present.iloc[n]:
                    token = (
                        "-999"
                        if pd.isna(converted.iloc[n])
                        else format(converted.iloc[n], ".17g")
                    )
                    lines[row] = _replace_token(lines[row], column, token)
            if header_line is None:
                new_header = header.copy()
                new_header[column] = "sm"
                lines.insert(0, " ".join(new_header) + "\n")
            else:
                lines[header_line] = _replace_token(lines[header_line], column, "sm")
            frame = frame.rename(columns={"xsmd": "sm"})
            frame["sm"] = converted.to_numpy()
            changes.append(
                "xsmd -> sm; canonical liquid-water content in kg m-2; no clipping"
            )
            if method != 0:
                forcing_manifest = {
                    "completed": True,
                    "original_method": method,
                    "source_unit": source_unit,
                    "input_sha256": forcing_sha256,
                    "output_sha256": sha256("".join(lines).encode()).hexdigest(),
                }
                context = SoilMigrationContext(
                    dict.fromkeys(
                        range(len(checked_cfg.get("sites", []))),
                        (layer_top, layer_depth),
                    ),
                    method,
                    forcing_manifest,
                    legacy_depth_is_thickness,
                )
        elif not canonical and method != 0:
            raise YamlUpgradeError(CONFLICT)
        elif source_unit not in {None, "kg m-2"}:
            raise YamlUpgradeError(
                f"--source-unit {source_unit} does not apply to a canonical sm column, "
                "which is always kg m-2; omit --source-unit, or convert volumetric or "
                "gravimetric observations before writing them as sm."
            )
        return context

    # Validate the paired result below so dry runs and writes both get
    # the soil converter's field-specific ValidationError diagnostics.
    with collect_profile_advisories() as notices:
        if from_tables:
            plan(cfg)
            result = cfg
        else:
            result = _migrate_resolved_document(
                cfg, source_schema, CURRENT_SCHEMA_VERSION, migration_context=plan,
                validate_output=False, water_use_converted=True,
            )
    if context is not None:
        changes.extend(context.notes)
    result["schema_version"] = CURRENT_SCHEMA_VERSION
    model = _strict_validate(result)
    with warnings.catch_warnings(record=True) as caught:
        warnings.simplefilter("always")
        state = model.to_df_state()
        convert_observed_soil_moisture(frame, state)
    if legacy and any(
        "smcap" in s.get("properties", {}).get("soil_observation", {})
        for s in cfg.get("sites", [])
    ):
        changes.append(RETIRED)
    return (
        result,
        "".join(lines),
        {
            "source_field": names[0] if names else None,
            "original_method": original_method,
            "resolved_method": method,
            "source_unit": source_unit,
            "output_unit": "kg m-2",
            "parameters": parameters,
            "row_count": len(frame),
            "legacy_observation_metadata": [
                deepcopy(site.get("properties", {}).get("soil_observation"))
                for site in cfg.get("sites", [])
            ]
            if legacy
            else [],
            "changes": changes,
            **({} if water_use is None else {"water_use": water_use.report}),
            "warnings": [
                *water_use_warnings, *notices, *(str(w.message) for w in caught)
            ],
            "layer_bounds": {
                str(i): [layer_top, layer_depth] for i in range(len(parameters))
            },
            "water_phase": "liquid",
            "density_scale": 1000 if parameters else None,
            "legacy_depth_scale": 0.001 if legacy_depth_is_thickness else None,
        },
    )


@dataclass(frozen=True)
class _SourceConfiguration:
    """A configuration read for conversion, and what it was read from."""

    document: dict
    # None when built from tables or a df_state, which are current already.
    schema: Optional[str]
    label: str
    water_use: Optional[WaterUseDepths] = None
    warnings: list = field(default_factory=list)


def _read_configuration(
    input_path: Path, payload: bytes, output_path: Path, from_ver: Optional[str]
) -> _SourceConfiguration:
    """Read a YAML, or build the configuration of tables or an older df_state."""
    if input_path.suffix.lower() not in {".nml", ".csv", ".pkl", ".pickle"}:
        raw = _load_detached(payload)
        _soil_selector_names(_raw_physics(raw))
        schema = resolve_document_schema(raw, from_ver)
        return _SourceConfiguration(raw, schema, schema)

    from .table import detect_table_version  # ruff: ignore[import-outside-top-level]
    from .yaml import (  # ruff: ignore[import-outside-top-level]
        _build_configuration,
        _resolve_canonical_runcontrol,
    )

    tables = input_path.suffix.lower() == ".nml"
    try:
        if tables:
            input_path = _resolve_canonical_runcontrol(input_path)
            from_ver = from_ver or detect_table_version(input_path.parent)
        built = _build_configuration(
            str(input_path), str(output_path), from_ver if tables else None
        )
    except click.ClickException as exc:
        raise YamlUpgradeError(exc.message) from exc
    if not built.wuh_in_m3:
        raise YamlUpgradeError(
            "This df_state was written after Wuh changed to mm, so its forcing needs no "
            "conversion. Convert it without --forcing."
        )
    with tempfile.TemporaryDirectory() as folder:
        draft = Path(folder) / "configuration.yml"
        built.config.to_yaml(draft, include_internal=True)
        document = _load_detached(draft.read_bytes())
    return _SourceConfiguration(
        document,
        None,
        f"tables {from_ver}" if tables else "df_state",
        depths_from_state(built.df_state)
        if state_observes_water_use(built.df_state)
        else None,
        built.warnings,
    )


def _unconverted_files(source_files, converted: str) -> list[str]:
    """Say so when the source read more forcing files than the one converted."""
    listed = _soil_raw(source_files)
    if not isinstance(listed, list) or len(listed) < 2:
        return []
    return [
        f"The source configuration lists {len(listed)} forcing files, and the new one "
        f"reads only {converted}. Convert every file, then list the converted files in "
        "model.control.forcing.file."
    ]


def _check_output_folders(outputs: list[Path]) -> None:
    """Check every directory needed to create the three files."""
    for output in outputs:
        for parent in output.parents:
            if parent.is_dir():
                break
            # A missing directory before '..' can hide a file after it.
            # On POSIX we must still check the directory before '..'.
            folder = parent.resolve()
            if folder.exists() and not folder.is_dir():
                raise YamlUpgradeError(
                    f"Cannot write {output}: {parent} is not a directory."
                )
            if any(_same_file(folder, other) for other in outputs):
                raise YamlUpgradeError(
                    f"Cannot write {output}: {parent} is also an output file."
                )


def convert_soil_observation_files(  # ruff: ignore[too-many-locals]
    input_path: Path,
    forcing_path: Path,
    output_path: Path,
    forcing_output: Path,
    manifest_path: Path,
    *,
    from_ver: Optional[str] = None,
    source_contract: Optional[str] = None,
    source_unit: Optional[str] = None,
    layer_top: Optional[float] = None,
    layer_depth: Optional[float] = None,
    legacy_depth_is_thickness: bool = False,
    drop_legacy: bool = False,
    dry_run: bool = False,
) -> dict:
    """Convert a configuration and its whitespace forcing without changing either.

    Besides soil moisture, this converts observed water use: releases up to
    2026.6.5 read ``Wuh`` in m3, and the new forcing gives it in mm. The
    configuration may be a YAML file, ``RunControl.nml`` or a df_state file.

    Explicit layer bounds are in metres. The returned manifest includes hashes,
    the original method, conversions and warnings. A dry run returns missing
    decisions in ``errors`` and never creates output files or directories.
    Input basenames and output basenames must each be unique in the manifest.
    Destinations must be distinct, new paths. YAML is written last, after the
    forcing and manifest; validation failures therefore publish no runnable YAML.
    """
    inputs = [Path(input_path), Path(forcing_path)]
    outputs = [Path(output_path), Path(forcing_output), Path(manifest_path)]
    report = {
        "completed": False,
        "dry_run": dry_run,
        "errors": [],
        "proposed_changes": [
            "Validate and upgrade the YAML/forcing pair",
            "Retain inputs and record hashes before publishing separate outputs",
        ],
        "input_hashes": {},
    }
    try:  # ruff: ignore[too-many-statements-in-try-clause] - one dry-run boundary encloses the transaction
        if len({p.name for p in inputs}) != len(inputs):
            raise YamlUpgradeError("Conversion inputs must have distinct basenames.")
        if len({p.name for p in outputs}) != len(outputs):
            raise YamlUpgradeError("Conversion outputs must have distinct basenames.")
        payloads = {p: p.read_bytes() for p in inputs}
        forcing_sha256 = sha256(payloads[inputs[1]]).hexdigest()
        report["input_hashes"] = {
            inputs[0].name: sha256(payloads[inputs[0]]).hexdigest(),
            inputs[1].name: forcing_sha256,
        }
        paths = inputs + outputs
        if any(
            _same_file(left, right)
            for i, left in enumerate(paths)
            for right in paths[i + 1:]
        ) or any(p.exists() or p.resolve().exists() for p in outputs):
            raise YamlUpgradeError(
                "Conversion outputs must be new, distinct paths; input files are never overwritten."
            )
        # Win32 cancels '..' before lookup, even under a missing directory.
        # Give both the check and recursive mkdir the parents Windows needs.
        if os.name == "nt":
            outputs = [
                p.parent.resolve() / p.name if ".." in p.parts else p for p in outputs
            ]
        _check_output_folders(outputs)
        source = _read_configuration(
            inputs[0], payloads[inputs[0]], outputs[0], from_ver
        )
        cfg, forcing, details = _prepare(
            source.document,
            payloads[inputs[1]].decode("utf-8"),
            forcing_sha256=forcing_sha256,
            source_schema=source.schema,
            source_contract=source_contract,
            source_unit=source_unit,
            layer_top=layer_top,
            layer_depth=layer_depth,
            legacy_depth_is_thickness=legacy_depth_is_thickness,
            drop_legacy=drop_legacy,
            table_depths=source.water_use,
        )
        details["warnings"][:0] = source.warnings
        # Point the new configuration at its paired forcing, retaining references.
        control = cfg.setdefault("model", {}).setdefault("control", {})
        forcing_config = control.setdefault("forcing", {})
        relative = os.path.relpath(outputs[1].resolve(), outputs[0].resolve().parent)
        old_file = forcing_config.get("file")
        details["warnings"].extend(_unconverted_files(old_file, outputs[1].name))
        forcing_config["file"] = (
            dict(old_file, value=relative) if isinstance(old_file, dict) else relative
        )
        _strict_validate(cfg)
        yaml_bytes = yaml.safe_dump(cfg, sort_keys=False, allow_unicode=False).encode(
            "utf-8"
        )
        forcing_bytes = forcing.encode("utf-8")
        report.update(
            details,
            source_schema=source.label,
            target_schema=CURRENT_SCHEMA_VERSION,
            output_hashes={
                outputs[0].name: sha256(yaml_bytes).hexdigest(),
                outputs[1].name: sha256(forcing_bytes).hexdigest(),
            },
        )
        if dry_run:
            return report
        report["completed"] = True
        manifest_bytes = (
            json.dumps(report, indent=2, ensure_ascii=True, allow_nan=False) + "\n"
        ).encode()
        # Exclusive creation also prevents a concurrent converter overwriting files.
        for path, content in (
            (outputs[1], forcing_bytes),
            (outputs[2], manifest_bytes),
            (outputs[0], yaml_bytes),
        ):
            path.parent.mkdir(parents=True, exist_ok=True)
            with path.open("xb") as stream:
                stream.write(content)
        return report
    except (ValueError, TypeError, OSError, YamlUpgradeError, yaml.YAMLError) as exc:
        if isinstance(exc, ValidationError):
            plain = YamlUpgradeError(_plain_validation_message(exc))
            if not dry_run:
                raise plain from exc
            exc = plain
        if not dry_run:
            raise
        if is_invalid_yaml_error(exc):
            report["error_code"] = "INVALID_YAML"
        elif is_graph_refusal(exc):
            report["issue_code"] = "INVALID_DOCUMENT"
        report["errors"].append(str(exc))
        return report
