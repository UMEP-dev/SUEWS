"""Pin what the YAML converter makes of every released sample configuration.

Every release tag whose tree holds the sample configuration is a released
schema a user may still hold. For each one this script

1. reads the sample configuration from the tag's own tree (``git show``), not
   from a schema label, and checks that the committed copy under
   ``test/fixtures/release_configs`` is byte-identical to it;
2. upgrades that copy with the converter in this checkout
   (``supy.util.converter.yaml_upgrade.upgrade_yaml``, ``from_ver`` = the tag)
   and writes the result under ``test/fixtures/release_configs/upgraded``;
3. records, in ``upgraded/manifest.json``, the tag's commit, the SHA-256 of
   its sample, and the commit and git blob id of the converter that produced
   the outputs (compare the blob with
   ``git rev-parse <commit>:src/supy/util/converter/yaml_upgrade.py``).

It also upgrades a few hand-made variants (``VARIANTS``) that exercise
converter behaviour no release sample reaches, such as STEBBS controls spelled
by their PascalCase bridge names; each variant's input and output are written
under ``upgraded/variants``.

``test/unit/test_field_names_converter.py`` then requires the converter of any
later checkout to reproduce the same data (mapping key order aside) and the
loader to accept it, so a change to how the converter renames fields is
checked against the converter it replaced. Regenerate only when an upgrade's
output is meant to change, and say why in the pull request.

Run from the repository root of a clone that has the release tags::

    python scripts/data_model/upgrade_release_fixtures.py
"""

from __future__ import annotations

import contextlib
import hashlib
import inspect
import io
import json
from pathlib import Path
import re
import subprocess
import sys

import yaml

from supy.util.converter.yaml_upgrade import upgrade_yaml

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


# name -> (from_ver, builder): inputs no release sample covers.
VARIANTS = {
    "pascal_controls_2026.6.5": ("2026.6.5", lambda: _with_pascal_controls("2026.6.5")),
    "pascal_controls_2026.6.dev3": ("2026.6.dev3", _dev3_pascal_controls),
    "daylight_spellings_2026.6.5": ("2026.6.5", _daylight_spellings),
    "snow_tau_spellings_2026.4.3": ("2026.4.3", _snow_tau_spellings),
    "fused_physics_2026.5": ("2026.5", _fused_physics_in_2026_5),
}


def _git(*args: str) -> str:
    """Run git and return its output; fail loudly on any error."""
    return subprocess.run(
        ["git", *args], capture_output=True, text=True, check=True
    ).stdout


def release_tags() -> list[str]:
    """Return the release tags whose tree holds the sample configuration."""
    tags = [tag for tag in _git("tag", "--list").split() if _RELEASE_TAG.match(tag)]
    held = []
    for tag in tags:
        probe = subprocess.run(
            ["git", "cat-file", "-e", f"{tag}:{SAMPLE}"],
            capture_output=True,
            check=False,
        )
        if probe.returncode == 0:
            held.append(tag)
    return sorted(held, key=lambda tag: tuple(int(part) for part in tag.split(".")))


def main() -> None:
    """Regenerate the upgraded release fixtures and their manifest."""
    running = Path(inspect.getsourcefile(upgrade_yaml)).resolve()
    if running != Path(CONVERTER).resolve():
        sys.exit(
            f"upgrade_yaml comes from {running}, not this checkout's {CONVERTER}: "
            "put this checkout's src first on PYTHONPATH"
        )
    tags = release_tags()
    if not tags:
        sys.exit("no release tags found: fetch them first (git fetch --tags)")
    UPGRADED.mkdir(parents=True, exist_ok=True)
    manifest = {
        "converter_commit": _git("rev-parse", "HEAD").strip(),
        "converter_blob": _git("hash-object", str(running)).strip(),
        # False when the converter file differs from the one at that commit
        # (an older converter checked out to pin its outputs); the blob is
        # then the converter's only identity.
        "converter_matches_commit": _git("hash-object", str(running)).strip()
        == _git("rev-parse", f"HEAD:{CONVERTER}").strip(),
        "releases": {},
    }
    for tag in tags:
        released = subprocess.run(
            ["git", "show", f"{tag}:{SAMPLE}"], capture_output=True, check=True
        ).stdout
        committed = (RELEASES / f"{tag}.yml").read_bytes()
        if committed != released:
            sys.exit(f"{RELEASES / f'{tag}.yml'} differs from {tag}:{SAMPLE}")
        with contextlib.redirect_stderr(io.StringIO()):
            upgrade_yaml(RELEASES / f"{tag}.yml", UPGRADED / f"{tag}.yml", from_ver=tag)
        manifest["releases"][tag] = {
            "tag_commit": _git("rev-list", "-n", "1", tag).strip(),
            "sample_sha256": hashlib.sha256(released).hexdigest(),
        }
    VARIANTS_DIR.mkdir(parents=True, exist_ok=True)
    manifest["variants"] = {}
    for name, (from_ver, build) in VARIANTS.items():
        source = VARIANTS_DIR / f"{name}.input.yml"
        source.write_text(yaml.safe_dump(build(), sort_keys=False), encoding="utf-8")
        with contextlib.redirect_stderr(io.StringIO()):
            upgrade_yaml(source, VARIANTS_DIR / f"{name}.yml", from_ver=from_ver)
        manifest["variants"][name] = {"from_ver": from_ver}
    (UPGRADED / "manifest.json").write_text(
        json.dumps(manifest, indent=2) + "\n", encoding="utf-8"
    )


if __name__ == "__main__":
    main()
