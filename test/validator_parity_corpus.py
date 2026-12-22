"""Corpus and snapshot helpers for the validator parity harness.

The validator is being restructured from three staged phases into one
normalise stage, one engine and one rule catalogue. This module pins what
the validator reports today on a fixed corpus of configurations, so each
restructuring step can show that its output did not move, or list exactly
how it moved.

Each corpus case is the packaged sample configuration (or a vendored
release fixture) with one or more targeted edits. A snapshot records, per
case and per entry point, the verdict and every issue as a stable tuple.

Regenerate the committed snapshot after an intended change with::

    python test/validator_parity_corpus.py --write

and state every difference in the pull request.
"""

from __future__ import annotations

import argparse
from collections import Counter
from collections.abc import Callable
import copy
import hashlib
from importlib.resources import files
from importlib.resources.abc import Traversable
import json
import logging
from pathlib import Path
import re
import shutil
import sys
import tempfile
from typing import Any
import warnings

from click.testing import CliRunner
import yaml

from supy.data_model.validation.engine import validate_config

REPO_ROOT = Path(__file__).resolve().parents[1]
SNAPSHOT_PATH = REPO_ROOT / "test" / "fixtures" / "validator_parity" / "snapshot.json"
RELEASE_DIR = REPO_ROOT / "test" / "fixtures" / "release_configs"

Mutation = Callable[[dict], None]


def _sample_dir() -> Traversable:
    return files("supy") / "sample_data"


def _load_sample() -> dict:
    sample = _sample_dir() / "sample_config.yml"
    return yaml.safe_load(sample.read_text(encoding="utf-8"))


def _site(cfg: dict, index: int = 0) -> dict:
    return cfg["sites"][index]


def _props(cfg: dict, index: int = 0) -> dict:
    return _site(cfg, index)["properties"]


def _set_value(node: dict, key: str, value: Any) -> None:
    """Set *key* on *node*, keeping a ``{value: ...}`` wrapper when present."""
    current = node.get(key)
    if isinstance(current, dict) and "value" in current:
        current["value"] = value
    else:
        node[key] = value


# --- mutations ------------------------------------------------------------


def _typo_lat(cfg: dict) -> None:
    props = _props(cfg)
    props["latt"] = props.pop("lat")


def _sfr_sum_off(cfg: dict) -> None:
    _set_value(_props(cfg)["land_cover"]["paved"], "sfr", 0.53)


def _bad_enum(cfg: dict) -> None:
    cfg["model"]["physics"]["net_radiation"] = "not_a_scheme"


def _typo_and_sfr(cfg: dict) -> None:
    _typo_lat(cfg)
    _sfr_sum_off(cfg)


def _bad_enum_and_sfr(cfg: dict) -> None:
    _bad_enum(cfg)
    _sfr_sum_off(cfg)


def _missing_bldgs(cfg: dict) -> None:
    del _props(cfg)["land_cover"]["bldgs"]


def _multi_site_missing(cfg: dict) -> None:
    second = copy.deepcopy(_site(cfg))
    second["name"] = "second_site"
    _set_value(second, "gridiv", 2)
    second["properties"].pop("pipecapacity", None)
    second["properties"]["land_cover"]["grass"].pop("sfr", None)
    cfg["sites"].append(second)


def _multi_site_duplicate_gridiv(cfg: dict) -> None:
    second = copy.deepcopy(_site(cfg))
    second["name"] = "second_site"
    cfg["sites"].append(second)


def _stebbs_on(cfg: dict) -> None:
    cfg["model"]["physics"]["stebbs"]["enabled"] = True


def _ohm_include_qf(cfg: dict) -> None:
    cfg["model"]["physics"]["storage_heat"] = {"ohm": {"include_qf": True}}


def _stebbs_anthropogenic_heat(cfg: dict) -> None:
    cfg["model"]["physics"]["emissions"]["heat"] = "stebbs"


def _storage_heat_stebbs(cfg: dict) -> None:
    cfg["model"]["physics"]["storage_heat"] = "stebbs"


def _lat_wrong_type(cfg: dict) -> None:
    _props(cfg)["lat"] = "abc"


def _roof_wrong_type(cfg: dict) -> None:
    _props(cfg)["vertical_layers"]["roofs"][0]["alb"] = "abc"


def _roofs_not_list(cfg: dict) -> None:
    _props(cfg)["vertical_layers"]["roofs"] = "not a list"


def _roof_temperature_item(cfg: dict) -> None:
    _site(cfg)["initial_states"]["roofs"][1]["temperature"] = {
        "value": [10.0, "warm", 10.0, 10.0, 10.0]
    }


def _second_site_wrong_lat(cfg: dict) -> None:
    second = copy.deepcopy(_site(cfg))
    second["name"] = "second_site"
    _set_value(second, "gridiv", 2)
    second["properties"]["lat"] = {"value": "north"}
    cfg["sites"].append(second)


def _all_sfr_zero(cfg: dict) -> None:
    for surface in _props(cfg)["land_cover"].values():
        if isinstance(surface, dict) and "sfr" in surface:
            surface["sfr"] = {"value": 0.0}


def _dls_half(cfg: dict) -> None:
    _props(cfg)["anthropogenic_emissions"]["enddls"] = None


def _rsl_rst_hoegstrom(cfg: dict) -> None:
    cfg["model"]["physics"]["roughness_sublayer"] = "hf08"
    cfg["model"]["physics"]["stability"] = "hoegstrom"


def _rsl_variable_bh71(cfg: dict) -> None:
    cfg["model"]["physics"]["roughness_sublayer"] = "variable"
    cfg["model"]["physics"]["stability"] = "bh71"


def _bad_rsl_name(cfg: dict) -> None:
    cfg["model"]["physics"]["roughness_sublayer"] = "constant"


def _legacy_stebbs_parameters(cfg: dict) -> None:
    stebbs = cfg["model"]["physics"]["stebbs"]
    stebbs["parameters"] = "default"


def _negative_alt(cfg: dict) -> None:
    _set_value(_props(cfg), "z", -5.0)


def _forcing_height_low(cfg: dict) -> None:
    _set_value(_props(cfg), "z", 1.0)


def _null_start(cfg: dict) -> None:
    control = cfg["model"]["control"]
    control["start_time"] = None
    control["end_time"] = None


def _unknown_top_key(cfg: dict) -> None:
    cfg["model"]["contrl"] = {"tstep": 300}


def _rename_key(node: dict, new: str, old: str) -> None:
    node[old] = node.pop(new)


def _legacy_spellings(cfg: dict) -> None:
    physics = cfg["model"]["physics"]
    _rename_key(physics, "net_radiation", "netradiationmethod")
    _rename_key(physics, "roughness_sublayer", "diagmethod")
    props = _props(cfg)
    _rename_key(props["land_cover"]["paved"], "soil_depth", "soildepth")
    _rename_key(props["snow"], "snow_albedo_max", "snowalbmax")
    _rename_key(props["building_archetype"], "thickness_wall_outer", "WallextThickness")
    _rename_key(props["stebbs"], "depth_ground", "GroundDepth")


def _legacy_and_current(cfg: dict) -> None:
    physics = cfg["model"]["physics"]
    physics["netradiationmethod"] = copy.deepcopy(physics["net_radiation"])


SAMPLE_CASES: dict[str, Mutation | None] = {
    "sample": None,
    "typo_lat": _typo_lat,
    "sfr_sum_off": _sfr_sum_off,
    "bad_enum": _bad_enum,
    "typo_and_sfr": _typo_and_sfr,
    "bad_enum_and_sfr": _bad_enum_and_sfr,
    "missing_bldgs": _missing_bldgs,
    "multi_site_missing": _multi_site_missing,
    "multi_site_duplicate_gridiv": _multi_site_duplicate_gridiv,
    "stebbs_on": _stebbs_on,
    "dls_half": _dls_half,
    "ohm_include_qf": _ohm_include_qf,
    "stebbs_anthropogenic_heat": _stebbs_anthropogenic_heat,
    "storage_heat_stebbs": _storage_heat_stebbs,
    "lat_wrong_type": _lat_wrong_type,
    "roof_wrong_type": _roof_wrong_type,
    "all_sfr_zero": _all_sfr_zero,
    "roofs_not_list": _roofs_not_list,
    "roof_temperature_item": _roof_temperature_item,
    "second_site_wrong_lat": _second_site_wrong_lat,
    "rsl_rst_hoegstrom": _rsl_rst_hoegstrom,
    "rsl_variable_bh71": _rsl_variable_bh71,
    "bad_rsl_name": _bad_rsl_name,
    "legacy_stebbs_parameters": _legacy_stebbs_parameters,
    "negative_z": _negative_alt,
    "forcing_height_low": _forcing_height_low,
    "null_start_end": _null_start,
    "unknown_model_key": _unknown_top_key,
    "legacy_spellings": _legacy_spellings,
    "legacy_and_current": _legacy_and_current,
}

#: Python entry-point profiles (``validate_config`` keyword arguments).
PROFILES: dict[str, dict[str, Any]] = {
    "engine": {"mode": "public", "science_fixes": "suggest"},
    "engine_dev": {"mode": "dev", "science_fixes": "suggest"},
    "engine_apply": {"mode": "public", "science_fixes": "apply"},
}

#: ``suews validate`` profiles (extra command-line arguments). Each runs in its
#: own copy of the case directory, because the command writes files there.
CLI_PROFILES: dict[str, list[str]] = {
    "cli": [],
    "cli_apply": ["--science-fixes", "apply"],
    "cli_dev": ["--mode", "dev"],
    "cli_forcing_off": ["--forcing", "off"],
    "cli_collect": ["--continue-on-error"],
    "cli_stop": ["--stop-on-error"],
}


#: Cases also run through ``suews validate``. The command reaches the same
#: checks as ``validate_config`` (compared on every case above), so its own
#: profiles cover the cases that exercise what only the command does: the
#: JSON envelope and exit code, the updated YAML it writes on success and on
#: each kind of failure, its public-mode gate, and the text renames of its
#: structural step. A command run costs about ten times an engine run, so
#: the full corpus would add several minutes of CPU to every pull request.
CLI_CASES: tuple[str, ...] = (
    "sample",
    "legacy_spellings",
    "legacy_and_current",
    "stebbs_on",
    "typo_and_sfr",
    "bad_enum_and_sfr",
    "unknown_model_key",
    "release_2026.6.5",
)


#: Command profiles that run on only some of ``CLI_CASES``. Each covers one
#: option of the command, so it runs on the cases where that option can change
#: the outcome; the rest run on every case in ``CLI_CASES``.
CLI_PROFILE_CASES: dict[str, tuple[str, ...]] = {
    "cli_dev": ("sample", "unknown_model_key"),
    "cli_forcing_off": ("sample",),
    "cli_collect": ("typo_and_sfr", "bad_enum_and_sfr"),
    "cli_stop": ("typo_and_sfr", "bad_enum_and_sfr"),
}


def cli_profiles_for(case: str) -> list[str]:
    """Return the command profiles that run on *case*."""
    if case not in CLI_CASES:
        return []
    return [
        name for name in CLI_PROFILES
        if case in CLI_PROFILE_CASES.get(name, CLI_CASES)
    ]


def case_names() -> list[str]:
    """Return every corpus case name, in a stable order."""
    names = list(SAMPLE_CASES)
    names += [f"release_{path.stem}" for path in sorted(RELEASE_DIR.glob("*.yml"))]
    return names


def write_case(name: str, dest_dir: Path) -> Path:
    """Write corpus case *name* (with the sample forcing beside it) into *dest_dir*."""
    for item in _sample_dir().iterdir():
        if item.is_file() and not item.name.endswith(".yml"):
            (dest_dir / item.name).write_bytes(item.read_bytes())
    case_path = dest_dir / f"{name}.yml"
    if name.startswith("release_"):
        shutil.copy(RELEASE_DIR / f"{name.removeprefix('release_')}.yml", case_path)
        return case_path
    cfg = _load_sample()
    mutate = SAMPLE_CASES[name]
    if mutate is not None:
        mutate(cfg)
    case_path.write_text(yaml.safe_dump(cfg, sort_keys=False), encoding="utf-8")
    return case_path


# --- snapshot -------------------------------------------------------------

_TMP_RE = re.compile(r"(/[^\s'\"]*?)?/(tmp|var/folders)[^\s'\"]*")
_SCRUBBED_PATH_RE = re.compile(r"<tmp>[^\s'\"]*")
# The CLI stages its evidence in a randomly named hidden directory.
_STAGING_RE = re.compile(r"\.suews-validate-[A-Za-z0-9_]+")


def _scrub(text: Any, case_dir: Path | None = None) -> Any:
    """Replace temporary paths in *text* so digests match across platforms."""
    if not isinstance(text, str):
        return text
    if case_dir is not None:
        forms = {str(case_dir), case_dir.as_posix(), str(case_dir.resolve())}
        # Longest first, so a resolved alias (``/private/var/...`` on macOS)
        # is replaced whole before the shorter form it contains.
        for form in sorted(forms, key=len, reverse=True):
            text = text.replace(form, "<tmp>")
    text = _TMP_RE.sub("<tmp>", text)
    text = _STAGING_RE.sub(".suews-validate-<id>", text)
    # Windows separators inside a scrubbed path read the same as POSIX ones.
    return _SCRUBBED_PATH_RE.sub(lambda m: m.group(0).replace("\\", "/"), text)


def _field(issue: Any, name: str) -> Any:
    if isinstance(issue, dict):
        return issue.get(name)
    return getattr(issue, name)


_FLOAT_RE = re.compile(r"-?\d+\.\d+(?:[eE][-+]?\d+)?")


def _stable(value: Any, case_dir: Path | None = None) -> Any:
    """Return *value* with floats rounded and temporary paths scrubbed.

    Floats keep six significant figures, so a last-digit difference between
    platforms does not read as a behaviour change.
    """
    if isinstance(value, bool) or value is None or isinstance(value, int):
        return value
    if isinstance(value, float):
        return float(f"{value:.6g}")
    if isinstance(value, str):
        return _scrub(value, case_dir)
    if isinstance(value, dict):
        return {str(k): _stable(v, case_dir) for k, v in value.items()}
    if isinstance(value, (list, tuple)):
        return [_stable(v, case_dir) for v in value]
    return _scrub(str(value), case_dir)


def _digest(value: Any, case_dir: Path | None = None) -> str:
    """Return a short digest of *value* after :func:`_stable`."""
    text = json.dumps(_stable(value, case_dir), sort_keys=True, default=str)
    return hashlib.sha1(text.encode("utf-8")).hexdigest()[:10]


def _issue_row(issue: Any, case_dir: Path | None = None) -> str:
    """Return one issue as a stable ``|``-joined row.

    The message and the suggested value are stored as short digests to keep
    the snapshot small; a changed digest means the wording or the proposal
    moved, and the check run prints the new wording.
    """
    message = _scrub(_field(issue, "message"), case_dir) or ""
    digest = hashlib.sha1(message.encode("utf-8")).hexdigest()[:10]
    suggested = _field(issue, "suggested_value")
    fields = [
        _field(issue, "severity"),
        _field(issue, "code"),
        _field(issue, "yaml_path"),
        _field(issue, "site_index"),
        _field(issue, "site_gridid"),
        _field(issue, "rule_id"),
        _field(issue, "verdict"),
        "fixed" if _field(issue, "applied_fix") else "",
        "" if suggested is None else _digest(suggested, case_dir),
        digest,
    ]
    return "|".join("" if f is None else str(f) for f in fields)


_LAST_MESSAGES: dict[str, str] = {}


def _byte_digest(path: Path) -> str:
    """Return a digest of *path*'s bytes: the input must not change at all."""
    return hashlib.sha1(path.read_bytes()).hexdigest()[:10]


def _inventory(case_dir: Path) -> set[Path]:
    """Return every file and directory under *case_dir*, hidden ones included."""
    return set(case_dir.rglob("*"))


def _new_files(case_dir: Path, before: set[Path]) -> dict[str, str]:
    """Return ``relative path: content digest`` for entries created since *before*.

    Hidden staging directories are walked too: a rejected configuration's
    evidence lives there. Their random names are scrubbed so the relative
    paths compare across runs.
    """
    return {
        _scrub(p.relative_to(case_dir).as_posix(), case_dir): (
            "dir" if p.is_dir() else _artefact_digest(p, case_dir)
        )
        for p in sorted(_inventory(case_dir) - before)
    }


def _run_one(cfg_path: Path, profile: dict[str, Any]) -> dict[str, Any]:
    case_dir = cfg_path.parent
    input_digest = _byte_digest(cfg_path)
    before = _inventory(case_dir)
    with warnings.catch_warnings():
        warnings.simplefilter("ignore")
        report = validate_config(str(cfg_path), **profile)
    issues = sorted(
        _issue_row(issue, case_dir)
        for phase in report.phases
        for issue in phase.issues
    )
    messages = {
        _issue_row(issue, case_dir): _scrub(issue.message, case_dir)
        for phase in report.phases
        for issue in phase.issues
    }
    _LAST_MESSAGES.update(messages)
    return {
        "verdict": report.verdict,
        "issues": issues,
        # The whole public serialisation (categories, rule evaluations, and
        # findings), so a field the rows above leave out still counts.
        "report_digest": _digest(report.to_dict(), case_dir),
        "input_unchanged": _byte_digest(cfg_path) == input_digest,
        # The engine writes nothing unless asked to.
        "written": _new_files(case_dir, before),
    }


def _find_report(node: Any, path: str = "") -> tuple[str, dict[str, Any]] | None:
    """Return ``(dotted path, mapping)`` for the first validation report mapping.

    The path is recorded in the snapshot, so moving the report inside the
    envelope is a visible change rather than something the search absorbs.
    """
    if isinstance(node, dict):
        if isinstance(node.get("findings"), list) and "overall_status" in node:
            return path or "<root>", node
        for key, value in node.items():
            found = _find_report(value, f"{path}.{key}" if path else str(key))
            if found is not None:
                return found
    elif isinstance(node, list):
        for index, value in enumerate(node):
            found = _find_report(value, f"{path}[{index}]")
            if found is not None:
                return found
    return None


def _key_paths(node: Any, path: str = "") -> list[str]:
    """Return the dotted key paths of an envelope.

    Values are left out: the ``meta`` block carries versions and times. The
    set of keys is the shape a JSON consumer depends on.
    """
    paths: list[str] = []
    if isinstance(node, dict):
        for key, value in node.items():
            child = f"{path}.{key}" if path else str(key)
            paths.append(child)
            paths.extend(_key_paths(value, child))
    return paths


def _without_meta_values(envelope: dict[str, Any]) -> dict[str, Any]:
    """Return *envelope* with each ``meta`` value replaced by its type name."""
    meta = envelope.get("meta")
    if not isinstance(meta, dict):
        return envelope
    return {
        **envelope,
        "meta": {key: type(value).__name__ for key, value in meta.items()},
    }


def _short_findings(findings: list[dict[str, Any]], case_dir: Path) -> list[dict]:
    """Return *findings* with each ``changes`` list replaced by its digest.

    Clearing an unused block lists hundreds of values. The digest shows that
    they changed, as it does for messages and suggested values in the rows.
    """
    return [
        {**f, "changes": _digest(f["changes"], case_dir)} if "changes" in f else f
        for f in findings
    ]


def _message_rows(entries: Any, case_dir: Path) -> list[str]:
    """Return envelope ``errors`` or ``warnings`` as stable rows."""
    return sorted(
        "|".join((
            str(entry.get("severity") or ""),
            str(entry.get("code") or ""),
            str(entry.get("yaml_path") or ""),
            hashlib.sha1(
                (_scrub(str(entry.get("message") or ""), case_dir) or "").encode(
                    "utf-8"
                )
            ).hexdigest()[:10],
        ))
        for entry in entries or []
        if isinstance(entry, dict)
    )


def _artefact_digest(path: Path, case_dir: Path) -> str:
    """Return a digest of a written file's content, normalised for platforms.

    YAML and JSON are compared as data (comments and key order do not count);
    text is compared line by line with paths scrubbed and floats rounded.
    """
    if not path.is_file():
        return "not-a-file"
    text = path.read_text(encoding="utf-8")
    if path.suffix in {".yml", ".yaml"}:
        return _digest(yaml.safe_load(text), case_dir)
    if path.suffix == ".json":
        return _digest(json.loads(text), case_dir)
    text = _FLOAT_RE.sub(lambda m: f"{float(m.group(0)):.6g}", _scrub(text, case_dir))
    return hashlib.sha1(text.encode("utf-8")).hexdigest()[:10]


def _run_cli(cfg_path: Path, args: list[str]) -> dict[str, Any]:
    """Run ``suews validate --format json`` on *cfg_path* and record the outcome.

    Besides the issues, the record names the files the command leaves in the
    case directory (hidden staging directories excluded), since the command's
    written artefacts are part of its contract.
    """
    # Imported here so the engine profiles stay usable without the CLI stack.
    from supy.cmd.validate_config import (  # ruff: ignore[import-outside-top-level]
        cli as validate_cli,
    )

    case_dir = cfg_path.parent
    before = _inventory(case_dir)
    input_digest = _byte_digest(cfg_path)
    with warnings.catch_warnings():
        warnings.simplefilter("ignore")
        result = CliRunner().invoke(
            validate_cli, [str(cfg_path), "--format", "json", *args]
        )
    try:
        # stdout alone: a consumer pipes stdout into a JSON parser, so an
        # envelope that moves to stderr must not parse here.
        envelope = json.loads(result.stdout)
    except json.JSONDecodeError:
        # Recorded, not swallowed: a crash before the JSON envelope must
        # differ from every snapshot taken while the command still answered.
        envelope = {"status": "invalid_json", "errors": [{"message": result.output}]}
    report_at, report = _find_report(envelope) or ("", {})
    findings = report.get("findings") or []
    data = envelope.get("data") if isinstance(envelope.get("data"), dict) else {}
    if isinstance(data.get("findings"), list):
        data = {**data, "findings": _short_findings(data["findings"], case_dir)}
    issues = sorted(
        _issue_row(issue, case_dir)
        for issue in findings
    )
    _LAST_MESSAGES.update({
        _issue_row(issue, case_dir): _scrub(issue.get("message"), case_dir)
        for issue in findings
    })
    written = _new_files(case_dir, before)
    return {
        "status": envelope.get("status"),
        "verdict": report.get("verdict"),
        "data": {
            key: _stable(value, case_dir)
            for key, value in sorted(data.items())
            if key != "validation_report"
        },
        "report_at": report_at,
        "envelope_keys": sorted(_key_paths(envelope)),
        "issues": issues,
        "errors": _message_rows(envelope.get("errors"), case_dir),
        "warnings": _message_rows(envelope.get("warnings"), case_dir),
        "exit_code": result.exit_code,
        "stderr_empty": not result.stderr.strip(),
        "input_unchanged": _byte_digest(cfg_path) == input_digest,
        "written": written,
        # The whole envelope as a JSON consumer reads it: field presence,
        # types and values, with the volatile ``meta`` values reduced to
        # their types.
        "envelope_digest": _digest(_without_meta_values(envelope), case_dir),
    }


def snapshot_case(
    name: str, *, engine: bool = True, cli: bool = True
) -> dict[str, Any]:
    """Run corpus case *name* in private directories.

    ``engine`` selects the ``validate_config`` profiles, which need no
    compiled code; ``cli`` selects the ``suews validate`` profiles, whose
    run-readiness checks probe the compiled backend.
    """
    logger = logging.getLogger("SuPy")
    previous_level = logger.level
    logger.setLevel(logging.ERROR)
    record: dict[str, Any] = {}
    try:
        if engine:
            with tempfile.TemporaryDirectory(prefix="validator-parity-") as tmp:
                case_path = write_case(name, Path(tmp))
                for prof_name, prof in PROFILES.items():
                    record[prof_name] = _run_one(case_path, prof)
        if cli:
            for prof_name in cli_profiles_for(name):
                args = CLI_PROFILES[prof_name]
                with tempfile.TemporaryDirectory(prefix="validator-parity-") as tmp:
                    case_path = write_case(name, Path(tmp))
                    record[prof_name] = _run_cli(case_path, args)
    finally:
        logger.setLevel(previous_level)
    return record


def build_snapshot() -> dict[str, Any]:
    """Run every corpus case under every profile and return the snapshot."""
    return {name: snapshot_case(name) for name in case_names()}


def load_snapshot() -> dict[str, Any]:
    """Load the committed snapshot."""
    return json.loads(SNAPSHOT_PATH.read_text(encoding="utf-8"))


def diff_snapshots(old: dict[str, Any], new: dict[str, Any]) -> list[str]:
    """Return human-readable differences between two snapshots."""
    lines: list[str] = []
    for case in sorted(set(old) | set(new)):
        if case not in old or case not in new:
            lines.append(f"{case}: present only in {'new' if case in new else 'old'}")
            continue
        for prof in sorted(set(old[case]) | set(new[case])):
            a = old[case].get(prof)
            b = new[case].get(prof)
            if a == b:
                continue
            if a is None or b is None:
                lines.append(f"{case}/{prof}: profile missing on one side")
                continue
            if a["verdict"] != b["verdict"]:
                lines.append(f"{case}/{prof}: verdict {a['verdict']} -> {b['verdict']}")
            # Every recorded field except the issue rows, which are listed below.
            for key in sorted((set(a) | set(b)) - {"verdict", "issues"}):
                if a.get(key) != b.get(key):
                    lines.append(f"{case}/{prof}: {key} {a.get(key)} -> {b.get(key)}")
            # Counters, not sets: a duplicated or lost repeat of a row counts.
            old_rows = Counter(a["issues"])
            new_rows = Counter(b["issues"])
            for row in sorted((old_rows - new_rows).elements()):
                lines.append(f"{case}/{prof}: - {row}")
            for row in sorted((new_rows - old_rows).elements()):
                lines.append(f"{case}/{prof}: + {row}")
                if row in _LAST_MESSAGES:
                    lines.append(f"      {_LAST_MESSAGES[row]}")
    return lines


def main(argv: list[str] | None = None) -> int:
    """Write or check the snapshot from the command line."""
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("--write", action="store_true", help="rewrite the snapshot")
    args = parser.parse_args(argv)
    snapshot = build_snapshot()
    if args.write:
        SNAPSHOT_PATH.parent.mkdir(parents=True, exist_ok=True)
        SNAPSHOT_PATH.write_text(
            json.dumps(snapshot, indent=1, sort_keys=True) + "\n", encoding="utf-8"
        )
        print(f"wrote {SNAPSHOT_PATH.relative_to(REPO_ROOT)} ({len(snapshot)} cases)")
        return 0
    differences = diff_snapshots(load_snapshot(), snapshot)
    print("\n".join(differences) or "no differences")
    return 1 if differences else 0


if __name__ == "__main__":
    sys.exit(main())
