"""Keep source matches distinct from agreement, including five planted faults."""

from dataclasses import replace
import json

import pytest

from scripts.data_model.check_against_source import (
    hits,
    matcher,
    value_source,
)
from scripts.data_model.drift import (
    ROOT,
    drift,
    evidence,
    locate,
    routines,
)
from scripts.data_model.trace_dependencies import field, main, value
from supy.data_model.validation.read_conditions import compile_activation_graph

pytestmark = [pytest.mark.tooling, pytest.mark.contract("C-TOOLING")]


def test_multiple_sites_of_one_statement(tmp_path):
    file = tmp_path / "sample.f95"
    file.write_text(
        "SUBROUTINE flux\na = b\na = b\nEND SUBROUTINE flux\n", encoding="utf-8"
    )
    anchor = {"path": file.name, "routine": "flux", "statement": "a = b"}
    assert list(locate(routines(file), anchor)) == [2, 3]


def test_source_text(capsys):
    main(["source", "narp_emissivity_snow"])
    text = capsys.readouterr().out
    assert "found in the declared routine, condition to be read by you" in text
    assert "NARP_EMIS_SNOW" in text and "LUP_SNOW" in text
    assert "yaml_config.rs" in text and "site.py" in text


def test_array_candidate_is_separate(capsys):
    main(["source", "temp_daily_mean", "--json"])
    answer = json.loads(capsys.readouterr().out)
    routine = next(
        v for k, v in answer["routines"].items() if k.endswith(":update_WaterUse")
    )
    assert any("HDD_id(9)" in line for line in routine["array_candidates"])
    assert routine["status"] == "unknown"


@pytest.fixture
def carbon_link():
    links = compile_activation_graph().provides_to("anthropogenic_co2")
    return next(e for e in links if e.target == "biogenic_co2")


def test_link_evidence(capsys, carbon_link):
    key = carbon_link.declared
    main(["source", "anthropogenic_co2>biogenic_co2", "--json"])
    row = json.loads(capsys.readouterr().out)[key]
    assert row["evidence"]["read_at"] and row["evidence"]["written_at"]
    for side in ("written_at", "read_at"):
        assert all(anchor["lines"] for anchor in row["evidence"][side])
    assert row["declaration"]["quantity"] == [row["evidence"]["quantity"]]


@pytest.mark.parametrize("fault", ["reverse", "remove"])
def test_wrong_declaration(fault):
    graph = replace(compile_activation_graph())
    path = field(graph, "narp_emissivity_snow")
    (edge,) = graph.provides_to(path)
    (atom,) = edge.condition[0]
    wrong = replace(atom, op="not_in" if atom.op == "in" else "in")
    remaining = tuple(e for e in graph.provisions.edges if e != edge)
    if fault == "reverse":
        remaining += (replace(edge, condition=((wrong,),)),)
    graph.provisions = replace(graph.provisions, edges=remaining)
    answer = value_source(graph, value(graph, path))
    text = json.dumps(answer)
    assert "confirmed" not in text and "agrees" not in text.lower()
    if fault == "reverse":
        assert "disabled" in answer["declaration"]["uses_when"]
        assert "found in the declared routine" in text
    else:
        assert answer["declaration"]["uses_when"] == "unknown"
        assert not answer["routines"]


@pytest.mark.parametrize("fault", ["edit", "delete", "move", "loss"])
def test_statement_drift(tmp_path, fault, carbon_link):
    key = carbon_link.declared
    entry = evidence(ROOT)[key]
    anchor = entry["written_at" if fault == "loss" else "read_at"][0]
    path, statement = anchor["path"], anchor["statement"]
    source = (ROOT / path).read_text(encoding="utf-8")
    assert statement in source
    copied = tmp_path / path
    copied.parent.mkdir(parents=True)
    ledger = tmp_path / "dev-ref/process-links.json"
    ledger.parent.mkdir()
    ledger.write_text(json.dumps({key: entry}), encoding="utf-8")
    copied.write_text(source, encoding="utf-8")
    assert not drift([path], tmp_path)["statements"]
    replacement = statement + " + 1" if fault == "edit" else ""
    changed = source.replace(statement, replacement, 1 if fault == "loss" else -1)
    if fault == "loss":
        assert anchor["times"] == 2 and statement in changed
    if fault == "move":
        changed += f"\nSUBROUTINE elsewhere\n{statement}\nEND SUBROUTINE elsewhere\n"
    copied.write_text(changed, encoding="utf-8")
    report = drift([path], tmp_path)
    assert report["statements"][0]["statement"] == statement
    assert report["warning"] == "changed or missing statements"


def test_names_in_code_only():
    rows = enumerate(
        [
            "! foo",
            "call x ! foo",
            "x // foo",
            "x # foo",
            "SUBROUTINE work( &",
            " foo)",
            "a=foo_surf",
            "x=foo",
        ],
        1,
    )
    assert hits(rows, matcher(["foo"])) == ["7 a=foo_surf", "8 x=foo"]


def test_count_and_continuation_on_writer(tmp_path):
    file = tmp_path / "sample.f95"
    statement = "a = b &\n+ c"
    file.write_text(
        f"SUBROUTINE work\n{statement}\na = b &\n+ d\nEND SUBROUTINE work\n",
        encoding="utf-8",
    )
    row = {"path": file.name, "routine": "work", "statement": statement, "times": 2}
    ledger = tmp_path / "dev-ref/process-links.json"
    ledger.parent.mkdir()
    entry = {"written_at": [row], "read_at": []}
    ledger.write_text(json.dumps(dict.fromkeys(["a", "b"], entry)), encoding="utf-8")
    for path in (str(file), "./sample.f95"):
        (warning,) = drift([path], tmp_path)["statements"]
        assert warning["lines"] == [2] and warning["nearest"] == "5 + d"
        assert len(warning["links"]) == 2
    assert drift(["bad"], tmp_path)["warning"] == "not covered"
