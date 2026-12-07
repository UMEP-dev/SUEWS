"""Pin what a baseline YAML converter makes of every released sample configuration.

Every release tag whose tree holds the sample configuration is a released
schema a user may still hold. For each one this script

1. reads the sample configuration from the tag's own tree (``git show``), not
   from a schema label, and checks that the committed copy under
   ``test/fixtures/release_configs`` is byte-identical to it;
2. upgrades that copy with the converter of the *baseline* commit
   (``--baseline``, normally the master commit the change under review
   branches from) and writes the result under
   ``test/fixtures/release_configs/upgraded``;
3. records, in ``upgraded/manifest.json``, the tag's commit and the SHA-256 of
   its sample, the baseline commit, and the git blob id of this script.

The baseline converter runs from a clean, detached worktree of the baseline
commit, in a child interpreter that imports ``supy`` only from that worktree's
``src`` (an editable install's import hook is removed first), so the whole
baseline tree, not one file, is what produced the outputs. Anyone can
regenerate the same outputs from the recorded baseline commit and this
script. The converter does not need the compiled extension.

It also upgrades a few hand-made variants (``VARIANTS``) that exercise
converter behaviour no release sample reaches; each variant's input and output
are written under ``upgraded/variants``.

``test/unit/test_field_names_converter.py`` then requires the converter of any
later checkout to reproduce the same data (mapping key order aside, and the
changes it names) and the loader to accept it. Regenerate only when an
upgrade's output is meant to change, and say why in the pull request.

The releases pinned are the ones the manifest already records, each checked
against its recorded tag commit, so a clone missing a tag stops rather than
writing a shorter manifest, and a newer tag in the clone is not fed silently
to an older baseline. Adding a release is a separate, named step
(``--add-release``); a clone's tags are listed only when no manifest exists
yet. Run from the repository root of a clone that has the release tags::

    python scripts/data_model/upgrade_release_fixtures.py --baseline <commit>
    python scripts/data_model/upgrade_release_fixtures.py --baseline <commit> \
        --add-release <tag>
"""

from __future__ import annotations

import argparse
import hashlib
import json
from pathlib import Path
import re
import subprocess
import sys
import tempfile

import yaml

SAMPLE = "src/supy/sample_data/sample_config.yml"
CONVERTER = "src/supy/util/converter/yaml_upgrade.py"
RELEASES = Path("test/fixtures/release_configs")
UPGRADED = RELEASES / "upgraded"
VARIANTS_DIR = UPGRADED / "variants"
_RELEASE_TAG = re.compile(r"^\d{4}\.\d{1,2}\.\d{1,2}$")

# The six STEBBS controls #1830 added at 2026.6.dev4, spelled by their
# PascalCase bridge column names, which the loader and the converter also take.
PASCAL_CONTROLS = {
    "InternalShading": {"value": 1},
    "ReductionFactorShading": {"value": 0.5},
    "TemperatureThresholdShading": {"value": 26.0},
    "RadiationThresholdShading": {"value": 250.0},
    "DestinationWasteHeat": {"value": 1},
    "FractionConvectiveHeating": {"value": 0.6},
}


def _with_pascal_controls(tag: str) -> dict:
    """Return the *tag* release sample with the PascalCase controls in each STEBBS block."""
    cfg = _load_release(tag)
    for site in cfg["sites"]:
        site["properties"]["stebbs"].update(PASCAL_CONTROLS)
    return cfg


def _dev3_pascal_controls() -> dict:
    """Return a minimal 2026.6.dev3 document holding the PascalCase controls."""
    return {
        "schema_version": "2026.6.dev3",
        "sites": [{"name": "variant", "properties": {"stebbs": dict(PASCAL_CONTROLS)}}],
    }


def _load_release(tag: str) -> dict:
    return yaml.safe_load((RELEASES / f"{tag}.yml").read_text(encoding="utf-8"))


def _daylight_spellings() -> dict:
    """Return the 2026.6.5 sample with daylight control spelled two old ways.

    ``DaylightControl`` (before 2026.5.dev3) holds 0 and ``control_daylight``
    (2026.5.dev11) holds 1; which value survives shows the collision order.
    """
    cfg = _load_release("2026.6.5")
    for site in cfg["sites"]:
        stebbs = site["properties"]["stebbs"]
        stebbs.pop("daylight_control", None)
        stebbs["DaylightControl"] = {"value": 0}
        stebbs["control_daylight"] = {"value": 1}
    return cfg


def _snow_tau_spellings() -> dict:
    """Return the 2026.4.3 sample whose snow block also holds ``tau_cold_snow``."""
    cfg = _load_release("2026.4.3")
    for site in cfg["sites"]:
        site["properties"]["snow"]["tau_cold_snow"] = {"value": 0.02}
    return cfg


def _fused_physics_in_2026_5() -> dict:
    """Return a minimal 2026.5 document still spelling a fused physics option."""
    return {
        "schema_version": "2026.5",
        "model": {"physics": {"netradiationmethod": {"value": 3}}},
    }


def _tank_volume_spellings() -> dict:
    """Return the 2026.6.5 sample spelling the hot-water tank volume two old ways."""
    cfg = _load_release("2026.6.5")
    for site in cfg["sites"]:
        archetype = site["properties"]["building_archetype"]
        archetype.pop("volume_hot_water_tank", None)
        archetype["WaterTankWaterVolume"] = {"value": 10}
        archetype["water_tank_water_volume"] = {"value": 20}
    return cfg


def _snow(block: dict) -> dict:
    """Return a minimal 2026.5 document whose site snow block is *block*."""
    return {
        "schema_version": "2026.5",
        "sites": [{"name": "variant", "properties": {"snow": block}}],
    }


# name -> (from_ver, builder): inputs no release sample covers.
VARIANTS = {
    "pascal_controls_2026.6.5": ("2026.6.5", lambda: _with_pascal_controls("2026.6.5")),
    "pascal_controls_2026.6.dev3": ("2026.6.dev3", _dev3_pascal_controls),
    "daylight_spellings_2026.6.5": ("2026.6.5", _daylight_spellings),
    "snow_tau_spellings_2026.4.3": ("2026.4.3", _snow_tau_spellings),
    "fused_physics_2026.5": ("2026.5", _fused_physics_in_2026_5),
    "tank_volume_spellings_2026.6.5": ("2026.6.5", _tank_volume_spellings),
    "fused_snow_2026.5": ("2026.5", lambda: _snow({"crwmax": {"value": 0.2}})),
    "snow_crwmax_spellings_2026.5": (
        "2026.5",
        lambda: _snow({
            "crwmax": {"value": 0.2},
            "water_holding_capacity_max": {"value": 0.25},
        }),
    ),
}


def _git(*args: str) -> str:
    """Run git and return its output; fail loudly on any error."""
    return subprocess.run(
        ["git", *args], capture_output=True, text=True, check=True
    ).stdout


def _holds_sample(tag: str) -> bool:
    """Return whether *tag*'s tree holds the sample configuration."""
    probe = subprocess.run(
        ["git", "cat-file", "-e", f"{tag}:{SAMPLE}"], capture_output=True, check=False
    )
    return probe.returncode == 0


def _by_version(tags: list[str]) -> list[str]:
    return sorted(tags, key=lambda tag: tuple(int(part) for part in tag.split(".")))


def release_tags() -> list[str]:
    """Return the clone's release tags whose tree holds the sample configuration."""
    tags = [tag for tag in _git("tag", "--list").split() if _RELEASE_TAG.match(tag)]
    return _by_version([tag for tag in tags if _holds_sample(tag)])


def _tag_commit(tag: str) -> str | None:
    probe = subprocess.run(
        ["git", "rev-list", "-n", "1", tag], capture_output=True, text=True, check=False
    )
    return probe.stdout.strip() if probe.returncode == 0 else None


def pinned_releases(added: list[str]) -> list[str]:
    """Return the releases to pin: the manifest's own, plus each of *added*.

    Each recorded release must resolve to its recorded tag commit. Without a
    manifest, the clone's release tags are listed (the first generation).
    """
    manifest = UPGRADED / "manifest.json"
    if not manifest.exists():
        tags = release_tags()
    else:
        recorded = json.loads(manifest.read_text(encoding="utf-8"))["releases"]
        for tag, entry in recorded.items():
            if _tag_commit(tag) != entry["tag_commit"]:
                sys.exit(
                    f"release {tag} is missing or moved (recorded commit "
                    f"{entry['tag_commit']}): fetch the tags (git fetch --tags)"
                )
        tags = list(recorded)
    for tag in added:
        if not _RELEASE_TAG.match(tag) or not _holds_sample(tag):
            sys.exit(f"{tag} is not a release tag holding {SAMPLE}")
        if tag not in tags:
            tags.append(tag)
    unpinned = sorted(set(release_tags()) - set(tags))
    if unpinned:
        print(f"not pinned (add with --add-release): {', '.join(unpinned)}")
    return _by_version(tags)


# Runs in the child interpreter: drop the editable install's import hook so
# ``supy`` comes from the baseline worktree only, then run the upgrades.
_CHILD = """
import contextlib, io, json, sys
sys.meta_path = [m for m in sys.meta_path if type(m).__name__ != "MesonpyMetaFinder"]
src = sys.argv[1]
sys.path.insert(0, src)
from supy.util.converter.yaml_upgrade import upgrade_yaml
import supy
if not supy.__file__.startswith(src):
    sys.exit(f"supy imported from {supy.__file__}, not {src}")
for source, target, from_ver in json.loads(sys.stdin.read()):
    with contextlib.redirect_stderr(io.StringIO()):
        upgrade_yaml(source, target, from_ver=from_ver)
"""


def _run_baseline(baseline: str, jobs: list[tuple[Path, Path, str]]) -> None:
    """Upgrade each (source, target, from_ver) job with the *baseline* converter."""
    with tempfile.TemporaryDirectory() as scratch:
        tree = Path(scratch) / "baseline"
        _git("worktree", "add", "--detach", str(tree), baseline)
        try:
            if _git("-C", str(tree), "status", "--porcelain").strip():
                sys.exit(f"the baseline worktree of {baseline} is not clean")
            payload = json.dumps([
                [str(s.resolve()), str(t.resolve()), v] for s, t, v in jobs
            ])
            subprocess.run(
                [sys.executable, "-c", _CHILD, str(tree / "src")],
                input=payload,
                text=True,
                check=True,
                cwd=scratch,
            )
        finally:
            _git("worktree", "remove", "--force", str(tree))


def main() -> None:
    """Regenerate the upgraded release fixtures and their manifest."""
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument(
        "--baseline",
        required=True,
        help="commit whose converter produces the pinned outputs",
    )
    parser.add_argument(
        "--add-release",
        action="append",
        default=[],
        metavar="TAG",
        help="pin a release tag the manifest does not record yet",
    )
    args = parser.parse_args()
    baseline = _git("rev-parse", "--verify", args.baseline + "^{commit}").strip()
    tags = pinned_releases(args.add_release)
    if not tags:
        sys.exit("no release tags found: fetch them first (git fetch --tags)")
    UPGRADED.mkdir(parents=True, exist_ok=True)
    VARIANTS_DIR.mkdir(parents=True, exist_ok=True)
    manifest = {
        "baseline_commit": baseline,
        "generator_blob": _git("hash-object", __file__).strip(),
        "releases": {},
        "variants": {},
    }
    jobs = []
    for tag in tags:
        released = subprocess.run(
            ["git", "show", f"{tag}:{SAMPLE}"], capture_output=True, check=True
        ).stdout
        committed = (RELEASES / f"{tag}.yml").read_bytes()
        if committed != released:
            sys.exit(f"{RELEASES / f'{tag}.yml'} differs from {tag}:{SAMPLE}")
        jobs.append((RELEASES / f"{tag}.yml", UPGRADED / f"{tag}.yml", tag))
        manifest["releases"][tag] = {
            "tag_commit": _git("rev-list", "-n", "1", tag).strip(),
            "sample_sha256": hashlib.sha256(released).hexdigest(),
        }
    for name, (from_ver, build) in VARIANTS.items():
        source = VARIANTS_DIR / f"{name}.input.yml"
        source.write_text(yaml.safe_dump(build(), sort_keys=False), encoding="utf-8")
        jobs.append((source, VARIANTS_DIR / f"{name}.yml", from_ver))
        manifest["variants"][name] = {"from_ver": from_ver}
    _run_baseline(baseline, jobs)
    (UPGRADED / "manifest.json").write_text(
        json.dumps(manifest, indent=2) + "\n", encoding="utf-8"
    )


if __name__ == "__main__":
    main()
