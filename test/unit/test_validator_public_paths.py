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

from copy import deepcopy
import json
from pathlib import Path
import re
from typing import Any, get_args

from click.testing import CliRunner
from pydantic import BaseModel
import pytest
from validator_parity_corpus import case_names, load_snapshot, write_case
import yaml

from supy.cmd.validate_config import cli
from supy.data_model.core.config import SUEWSConfig
from supy.data_model.validation import validate_config
from supy.data_model.validation.pipeline.document import format_pydantic_loc
from supy.data_model.validation.pipeline.report_schema import public_yaml_path
from supy.data_model.validation.read_conditions import schema_has_path

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID"),
]

_SNAPSHOT = load_snapshot()
_ROOT_KEYS = frozenset(SUEWSConfig.model_fields)
_PATH_RE = re.compile(r"[A-Za-z_][A-Za-z0-9_]*(?:\.[A-Za-z0-9_]+|\[\d+\])*")
_TOKEN_RE = re.compile(r"([^.\[\]]+)|\[(\d+)\]")


def _schema_field_names() -> frozenset[str]:
    """Return every field name and alias declared anywhere in the schema."""
    names: set[str] = set()
    seen: set[type] = set()
    stack: list[Any] = [SUEWSConfig]
    while stack:
        annotation = stack.pop()
        if isinstance(annotation, type) and issubclass(annotation, BaseModel):
            if annotation in seen:
                continue
            seen.add(annotation)
            for name, info in annotation.model_fields.items():
                names.add(name)
                if isinstance(info.alias, str):
                    names.add(info.alias)
                choices = getattr(info.validation_alias, "choices", ())
                names.update(c for c in choices if isinstance(c, str))
                stack.append(info.annotation)
        else:
            stack.extend(get_args(annotation))
    return frozenset(names)


_FIELD_NAMES = _schema_field_names()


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
    holds a mapping. Findings also report fields the file leaves out, so a
    path may go on past the document: the rest must then be a place the
    schema declares. Where the file spells an ancestor in an older form the
    schema cannot follow, each further key must at least be a field the
    schema declares somewhere.
    """
    if not _PATH_RE.fullmatch(path):
        return "not a dotted path of field names with bracketed indices"
    tokens = [(m.group(1), m.group(2)) for m in _TOKEN_RE.finditer(path)]
    if tokens[0][0] not in _ROOT_KEYS:
        return f"starts at {tokens[0][0]!r}, not at the document root"
    node = document
    for depth, (key, index) in enumerate(tokens):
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
            continue
        if schema_has_path(path):
            return None
        missing = [k for k, _ in tokens[depth:] if k is not None]
        unknown = [k for k in missing if k not in _FIELD_NAMES]
        parent_in_schema = depth == 0 or schema_has_path(_prefix(tokens[:depth]))
        if unknown or parent_in_schema:
            return f"{key!r} is not in the document and the schema has no field there"
        return None
    return None


def _prefix(tokens: list[tuple[str | None, str | None]]) -> str:
    """Rebuild a path from its tokens."""
    return "".join(
        f"[{index}]" if index is not None else (f".{key}" if i else key)
        for i, (key, index) in enumerate(tokens)
    )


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
        # A relative path goes where the schema declares it, not where a
        # surface name suggests: alb_id is an initial state.
        ("grass.alb_id", 0, "sites[0].initial_states.grass.alb_id"),
        ("name", 3, "sites[3].name"),
        # A key the user wrote is kept as written, whatever it is made of.
        ("sites[0].properties.bad[red]x", 0, "sites[0].properties.bad[red]x"),
        ("model.<<.x", None, "model.<<.x"),
        # A finding that belongs to no site names a key at the top of the
        # file: a legacy version key, or a duplicated key that stops parsing.
        ("config_version", None, "config_version"),
        ("1.0", None, "1.0"),
        # Not a field the schema places under a site, or not a path at all.
        ("same_albedo_roof", 0, None),
        ("ie_end in site KCL", None, None),
        ("storageheatmethod-ohmincqf", None, None),
        ("anthropogenic_emissions.startdls,enddls", 0, None),
        ("lat", None, None),
        ("", 0, None),
        (None, None, None),
        # More digits than Python converts to an integer (4300 by default).
        (f"sites.{'1' * 5000}.properties.lat", None, None),
        (f"sites.{'1' * 5000}.properties.lat", 0, "sites[0].properties.lat"),
    ],
)
def test_public_yaml_path_form(
    raw: str | None, site_index: int | None, expected: str | None
) -> None:
    """Relative, gridid-labelled and dotted site paths all take the one form.

    A value that is not a path, or that the schema does not place, names no
    field.
    """
    assert public_yaml_path(raw, site_index=site_index) == expected


@pytest.mark.parametrize(
    ("raw", "site_index", "expected"),
    [
        # Names the schema places under a site, and names that read as rule
        # labels, are kept when the producer read them off the document.
        ("lat", None, "lat"),
        ("properties", None, "properties"),
        ("paved.sfr", None, "paved.sfr"),
        ("my-key", None, "my-key"),
        ("my key", None, "my key"),
        ("lat", 0, "lat"),
        # The site is still written in the one form.
        ("sites.0.properties.my-key", None, "sites[0].properties.my-key"),
        (f"sites.{'1' * 5000}.lat", None, f"sites.{'1' * 5000}.lat"),
        ("", None, None),
        (None, None, None),
    ],
)
def test_rooted_path_keeps_the_keys_as_written(
    raw: str | None, site_index: int | None, expected: str | None
) -> None:
    """A path its producer read off the document is not reinterpreted."""
    assert public_yaml_path(raw, site_index=site_index, rooted=True) == expected


#: Keys a user might write at the top of the file that the schema does not
#: know: two it declares under a site, and two that are not identifiers.
_UNKNOWN_ROOT_KEYS = {
    "lat": 51.5,
    "properties": {"lat": 51.5},
    "my-key": 1,
    "my key": 2,
}


def _unknown_key_paths(findings: list[dict[str, Any]]) -> list[str | None]:
    return [
        finding["yaml_path"]
        for finding in findings
        if finding["rule_id"] == "schema_completeness"
        and finding["message"].startswith("Parameter not in standard schema")
    ]


def test_unknown_root_keys_keep_their_path_in_validate_config(
    sample_yaml_path: Path,
) -> None:
    """An unknown top-level key is reported at the key as written.

    The same report still roots a path a rule wrote relative to its site,
    and still gives no path to a finding about the whole document.
    """
    # ARRANGE
    document = yaml.safe_load(sample_yaml_path.read_text(encoding="utf-8"))
    document.update(deepcopy(_UNKNOWN_ROOT_KEYS))

    # ACT
    findings = [issue.to_finding_dict() for issue in validate_config(document).issues]

    # ASSERT
    assert sorted(_unknown_key_paths(findings)) == sorted(_UNKNOWN_ROOT_KEYS)
    by_rule = {
        rule: [f["yaml_path"] for f in findings if f["rule_id"] == rule]
        for rule in ("land_cover", "pydantic_model")
    }
    # The zero-fraction notice is written as ``land_cover.evetr``.
    assert "sites[0].properties.land_cover.evetr" in by_rule["land_cover"]
    # The model's own refusal of the unknown keys names no single field.
    assert by_rule["pydantic_model"] == [None]


def test_unknown_root_keys_keep_their_path_in_cli_json(
    sample_yaml_path: Path, tmp_path: Path
) -> None:
    """``suews validate --format json`` reports the same paths."""
    # ARRANGE
    path = tmp_path / "config.yml"
    extra = yaml.safe_dump(_UNKNOWN_ROOT_KEYS, sort_keys=False)
    path.write_text(
        sample_yaml_path.read_text(encoding="utf-8") + extra, encoding="utf-8"
    )

    # ACT
    result = CliRunner().invoke(cli, ["--format", "json", str(path)])

    # ASSERT
    data = json.loads(result.stdout)["data"]
    for findings in (data["findings"], data["validation_report"]["findings"]):
        assert sorted(_unknown_key_paths(findings)) == sorted(_UNKNOWN_ROOT_KEYS)
        assert "sites[0].properties.land_cover.evetr" in [
            f["yaml_path"] for f in findings if f["rule_id"] == "land_cover"
        ]


@pytest.mark.parametrize("key", ["lat", "my-key", "my key", "name"])
def test_duplicated_root_key_keeps_its_path(
    key: str, sample_yaml_path: Path, tmp_path: Path
) -> None:
    """A top-level key written twice is reported at that key."""
    # ARRANGE
    path = tmp_path / "config.yml"
    path.write_text(
        sample_yaml_path.read_text(encoding="utf-8") + f"{key}: 1\n{key}: 2\n",
        encoding="utf-8",
    )

    # ACT
    errors = validate_config(str(path)).errors

    # ASSERT
    assert [(issue.rule_id, issue.yaml_path) for issue in errors] == [
        ("yaml_parse_error", key)
    ]


def _site_props(**props: Any) -> dict[str, Any]:
    return {"sites": [{"properties": props}]}


@pytest.mark.parametrize(
    ("loc", "document", "expected"),
    [
        # A wrong-type value: Pydantic names the union arms after the field.
        (
            ("sites", 0, "properties", "lat", "RefValue[float]"),
            _site_props(lat="abc"),
            "sites[0].properties.lat",
        ),
        (
            ("sites", 0, "properties", "lat", "float"),
            _site_props(lat="abc"),
            "sites[0].properties.lat",
        ),
        (
            ("sites", 0, "properties", "lat", "RefValue[float]", "value"),
            _site_props(lat={"value": "abc"}),
            "sites[0].properties.lat.value",
        ),
        # A list index is written in brackets on the key holding the list.
        (
            ("sites", 0, "properties", "vertical_layers", "roofs", 0, "alb", "float"),
            _site_props(vertical_layers={"roofs": [{"alb": "abc"}]}),
            "sites[0].properties.vertical_layers.roofs[0].alb",
        ),
        (
            ("sites", 0, "properties", "height", "value", 1, "float"),
            _site_props(height={"value": [1.0, "abc"]}),
            "sites[0].properties.height.value[1]",
        ),
        # A list given where a single value belongs: every arm is dropped.
        (
            ("sites", 0, "properties", "lat", "RefValue[float]"),
            _site_props(lat=[1, 2]),
            "sites[0].properties.lat",
        ),
        (
            ("sites", 0, "properties", "lat", "float"),
            _site_props(lat=[1, 2]),
            "sites[0].properties.lat",
        ),
        # A primitive arm tried on a mapping the user wrote.
        (
            ("model", "control", "tstep", "int"),
            {"model": {"control": {"tstep": {"value": "x"}}}},
            "model.control.tstep",
        ),
        # A missing field and a key the schema does not know are kept.
        (
            ("sites", 0, "properties", "lat"),
            _site_props(),
            "sites[0].properties.lat",
        ),
        (
            ("sites", 0, "properties", "bad[red]x"),
            _site_props(**{"bad[red]x": 42}),
            "sites[0].properties.bad[red]x",
        ),
    ],
)
def test_pydantic_location_ends_at_the_written_key(
    loc: tuple[Any, ...], document: dict[str, Any], expected: str
) -> None:
    """A Pydantic location reads as the path of the key the user wrote."""
    error_type = "missing" if loc[-1] == "lat" and len(loc) == 4 else "value_error"
    assert format_pydantic_loc(loc, document, error_type=error_type) == expected
