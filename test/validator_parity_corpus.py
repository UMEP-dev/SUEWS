"""Configurations whose verdict and problems are written down in a snapshot.

Each case is the packaged sample with a few changes, or a configuration as an
older release had it. The snapshot holds the verdict and every problem by
severity, code and path. The words of a message are not in it: a test that needs
them names them itself. Each rule has a table of its own as well, so a case is
only here for something that a whole file shows.

After a change that is meant, write the snapshot again::

    python test/validator_parity_corpus.py --write

and state every difference in the pull request.
"""

from __future__ import annotations

import argparse
from collections import Counter
from importlib.resources import files
import json
from pathlib import Path
import shutil
import sys
import tempfile
from typing import Any

from edited_sample import edit, sample_with
import yaml

from supy.data_model.validation import validate_config

REPO_ROOT = Path(__file__).resolve().parents[1]
SNAPSHOT_PATH = REPO_ROOT / "test" / "fixtures" / "validator_parity" / "snapshot.json"
RELEASE_DIR = REPO_ROOT / "test" / "fixtures" / "release_configs"

PHYSICS = "model.physics"
SITE = "sites[0].properties"
COVER = f"{SITE}.land_cover"
SURFACES = ("paved", "bldgs", "dectr", "evetr", "grass", "bsoil", "water")

# What each case changes in the sample; ``...`` takes the field away.
SAMPLE_CASES: dict[str, dict[str, Any]] = {
    # No error: notices and suggestions of all kinds, at two sites that are not alike.
    "sample": {},
    "two_sites": {},
    # An experimental scheme, which only the mode ``dev`` accepts.
    "stebbs_on": {f"{PHYSICS}.stebbs.enabled": True},
    # Faults of a whole block, of all surfaces, of an item of a list, of a second site.
    "missing_bldgs": {f"{COVER}.bldgs": ...},
    "all_sfr_zero": {f"{COVER}.{surface}.sfr": 0.0 for surface in SURFACES},
    "roof_temperature_item": {
        "sites[0].initial_states.roofs[1].temperature": {
            "value": [10.0, "warm", 10.0, 10.0, 10.0]
        }
    },
    "multi_site_missing": {},
    # A misspelt name hides a field that is needed; a rule finds a fault beside it.
    "typo_and_sfr": {
        f"{SITE}.lat": ...,
        f"{SITE}.latt": 51.51,
        f"{COVER}.paved.sfr": 0.53,
    },
    # Names of older releases, which the report repeats as they are written.
    "legacy_spellings": {
        f"{PHYSICS}.net_radiation": ...,
        f"{PHYSICS}.netradiationmethod": {"narp": {"ldown": "air"}},
        f"{PHYSICS}.roughness_sublayer": ...,
        f"{PHYSICS}.diagmethod": "variable",
        f"{COVER}.paved.soil_depth": ...,
        f"{COVER}.paved.soildepth": 350.0,
        f"{SITE}.snow.snow_albedo_max": ...,
        f"{SITE}.snow.snowalbmax": 0.8,
        f"{SITE}.building_archetype.thickness_wall_outer": ...,
        f"{SITE}.building_archetype.WallextThickness": 0.1,
        f"{SITE}.stebbs.depth_ground": ...,
        f"{SITE}.stebbs.GroundDepth": 2.0,
    },
}

# Cases with a second site: how it differs from a copy of the first one.
SECOND_SITE: dict[str, dict[str, Any]] = {
    "two_sites": {
        "gridiv": 2,
        "properties.lat": -33.9,
        "properties.lng": 18.4,
        "properties.timezone": 2,
    },
    "multi_site_missing": {
        "gridiv": 2,
        "properties.pipecapacity": ...,
        "properties.land_cover.grass.sfr": ...,
    },
}

# The oldest release whose configuration is kept, and a late one.
RELEASE_CASES = ("release_2025.10.15", "release_2026.6.5")

CASES = (*SAMPLE_CASES, *RELEASE_CASES)

# Other options than the default ones, and the cases that are checked with them too:
# where they make a difference, and one with an error, which keeps every fix back.
OPTIONS: dict[str, tuple[dict[str, str], tuple[str, ...]]] = {
    "suggest": ({}, CASES),
    "apply": (
        {"science_fixes": "apply"},
        (
            "sample",
            "two_sites",
            "stebbs_on",
            "missing_bldgs",
            "roof_temperature_item",
            "typo_and_sfr",
            "legacy_spellings",
            "release_2026.6.5",
        ),
    ),
    "dev": ({"mode": "dev"}, ("stebbs_on",)),
}


def sample_case(name: str) -> dict[str, Any]:
    """Return the sample as the case *name* changes it."""
    config = sample_with(SAMPLE_CASES[name])
    if name in SECOND_SITE:
        (site,) = sample_with({})["sites"]
        config["sites"].append(edit(site, {"name": "second_site", **SECOND_SITE[name]}))
    return config


def write_case(name: str, folder: Path) -> Path:
    """Write the case *name* into *folder*, with the forcing of the sample."""
    for item in (files("supy") / "sample_data").iterdir():
        if item.is_file() and not item.name.endswith(".yml"):
            (folder / item.name).write_bytes(item.read_bytes())
    path = folder / f"{name}.yml"
    if name.startswith("release_"):
        shutil.copy(RELEASE_DIR / f"{name.removeprefix('release_')}.yml", path)
    else:
        text = yaml.safe_dump(sample_case(name), sort_keys=False)
        path.write_text(text, encoding="utf-8")
    return path


def reports_of(name: str) -> dict[str, dict[str, Any]]:
    """Check the case *name* with each of its options."""
    with tempfile.TemporaryDirectory() as folder:
        path = write_case(name, Path(folder))
        return {
            way: validate_config(path, **options).to_dict()
            for way, (options, cases) in OPTIONS.items()
            if name in cases
        }


def record_of(report: dict[str, Any]) -> dict[str, Any]:
    """Keep the verdict of a report, and each problem by severity, code and path."""
    problems = [
        "|".join(finding.get(key) or "" for key in ("severity", "code", "yaml_path"))
        for finding in report["findings"]
    ]
    return {"verdict": report["verdict"], "issues": sorted(problems)}


def load_snapshot() -> dict[str, Any]:
    """Return what the snapshot says about each case."""
    return json.loads(SNAPSHOT_PATH.read_text(encoding="utf-8"))


def differences(name: str, records: dict[str, Any]) -> list[str]:
    """Return where *records* of the case *name* differ from the snapshot."""
    snapshot = load_snapshot().get(name, {})
    lines = [f"{name}/{way}: is gone" for way in sorted(snapshot.keys() - records)]
    for way, record in records.items():
        before = snapshot.get(way, {"verdict": None, "issues": []})
        found = []
        if before["verdict"] != record["verdict"]:
            found.append(f"verdict: {before['verdict']} -> {record['verdict']}")
        # Counted, so that a problem listed twice is a difference.
        old, new = Counter(before["issues"]), Counter(record["issues"])
        found += [f"- {row}" for row in sorted((old - new).elements())]
        found += [f"+ {row}" for row in sorted((new - old).elements())]
        lines += [f"{name}/{way}: {line}" for line in found]
    return lines


def main(argv: list[str] | None = None) -> int:
    """Compare every case with the snapshot, or write the snapshot again."""
    parser = argparse.ArgumentParser(description=main.__doc__)
    parser.add_argument("--write", action="store_true", help="rewrite the snapshot")
    args = parser.parse_args(argv)
    records = {
        name: {way: record_of(report) for way, report in reports_of(name).items()}
        for name in CASES
    }
    if args.write:
        text = json.dumps(records, indent=1, sort_keys=True) + "\n"
        SNAPSHOT_PATH.write_text(text, encoding="utf-8")
        print(f"wrote {SNAPSHOT_PATH.relative_to(REPO_ROOT)} ({len(records)} cases)")
        return 0
    lines = [line for name in records for line in differences(name, records[name])]
    print("\n".join(lines) or "no differences")
    return 1 if lines else 0


if __name__ == "__main__":
    sys.exit(main())
