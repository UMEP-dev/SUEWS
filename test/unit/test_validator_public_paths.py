"""Every public finding path has one form and resolves in the document (gh#2871).

A finding's ``yaml_path`` is a full path from the document root, with list
indices in brackets (``sites[0].properties.land_cover.paved.sfr``), and a site
is named by its position in ``sites``, never by its gridid. A finding about no
single field (a model-level error, a summary note) has no path.

The parity corpus snapshot records every path the validator reports for each
corpus case, through ``validate_config`` and ``suews validate``; the parity
tests keep that snapshot equal to live output. Here each recorded path is
resolved against the case's configuration as written.
"""

from __future__ import annotations

from pathlib import Path
import re
from typing import Any

import pytest
from validator_parity_corpus import case_names, load_snapshot, write_case
import yaml

from supy.data_model.core.config import SUEWSConfig
from supy.data_model.validation.pipeline.report_schema import public_yaml_path

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID"),
]

_SNAPSHOT = load_snapshot()
_ROOT_KEYS = frozenset(SUEWSConfig.model_fields)
_PATH_RE = re.compile(r"[^.\[\]]+(?:\.[^.\[\]]+|\[\d+\])*")
_TOKEN_RE = re.compile(r"([^.\[\]]+)|\[(\d+)\]")


def _paths_in_record(record: dict[str, Any]) -> list[str | None]:
    """Return every finding path a snapshot record holds (``None`` = no path)."""
    paths: list[str | None] = []
    for key in ("issues", "errors", "warnings"):
        for row in record.get(key) or []:
            path = row.split("|")[2]
            paths.append(path or None)
    data = record.get("data")
    if isinstance(data, dict):
        for finding in data.get("findings") or []:
            paths.append(finding.get("yaml_path"))
        report = data.get("validation_report")
        if isinstance(report, dict):
            for finding in report.get("findings") or []:
                paths.append(finding.get("yaml_path"))
    return paths


def _form_error(document: Any, path: str) -> str | None:
    """Return why *path* does not fit *document*, or ``None`` when it does.

    The path must be rooted at a document key, use brackets exactly where the
    document holds a list (with the index in range) and dots exactly where it
    holds a mapping. A key the document does not hold ends the walk: findings
    report missing fields, and an older file may lack a whole block.
    """
    if not _PATH_RE.fullmatch(path):
        return "not a dotted path with bracketed indices"
    tokens = [(m.group(1), m.group(2)) for m in _TOKEN_RE.finditer(path)]
    if tokens[0][0] not in _ROOT_KEYS:
        return f"starts at {tokens[0][0]!r}, not at the document root"
    node = document
    for key, index in tokens:
        if index is not None:
            if not isinstance(node, list):
                return f"[{index}] on a value that is not a list"
            if int(index) >= len(node):
                return f"[{index}] is past the end of a list of {len(node)}"
            node = node[int(index)]
            continue
        if isinstance(node, list):
            return f"{key!r} written with a dot where the document holds a list"
        if not isinstance(node, dict):
            return f"{key!r} under a scalar value"
        if key in node:
            node = node[key]
        elif key.isdecimal() and int(key) in node:
            node = node[int(key)]
        else:
            return None
    return None


@pytest.mark.parametrize("case", case_names())
def test_every_reported_path_resolves_in_the_document(
    case: str, tmp_path: Path
) -> None:
    """Each path recorded for *case* fits the configuration as written."""
    # ARRANGE
    document = yaml.safe_load(write_case(case, tmp_path).read_text(encoding="utf-8"))

    # ACT
    problems = [
        f"{profile}: {path!r}: {why}"
        for profile, record in _SNAPSHOT[case].items()
        for path in _paths_in_record(record)
        if path is not None and (why := _form_error(document, path))
    ]

    # ASSERT
    assert not problems, "\n".join(sorted(set(problems)))


@pytest.mark.parametrize(
    ("raw", "site_index", "expected"),
    [
        ("lat", 0, "sites[0].properties.lat"),
        ("paved.sfr", 1, "sites[1].properties.land_cover.paved.sfr"),
        ("initial_states.paved", 0, "sites[0].initial_states.paved"),
        ("sites.0.properties.lat", None, "sites[0].properties.lat"),
        # A gridid in the index position yields to the finding's own site.
        ("sites.1001.properties.latt", 0, "sites[0].properties.latt"),
        (
            "sites[2].properties.vertical_layers.roofs[1].alb",
            2,
            "sites[2].properties.vertical_layers.roofs[1].alb",
        ),
        ("model.physics.net_radiation", 0, "model.physics.net_radiation"),
        ("schema_version", None, "schema_version"),
        ("", 0, None),
        (None, None, None),
    ],
)
def test_public_yaml_path_form(
    raw: str | None, site_index: int | None, expected: str | None
) -> None:
    """Relative, gridid-labelled and dotted site paths all take the one form."""
    assert public_yaml_path(raw, site_index=site_index) == expected
