"""A validation rule is declared in one place (``RulesRegistry.add_rule``)."""

from __future__ import annotations

from dataclasses import replace

from edited_sample import sample_with
import pytest

from supy.data_model.validation import problem_codes, validate_config
from supy.data_model.validation.catalogue.field_paths import property_paths
from supy.data_model.validation.catalogue.rules_core import (
    RuleMetadata,
    RulesRegistry,
    ValidationResult,
)
from supy.data_model.validation.catalogue.waiting import (
    parts_of,
    per_site,
    per_surface,
    what_decides,
)
from supy.data_model.validation.rules.land_cover_kernels import (
    NON_WATER_SURFACE_NAMES,
)
from supy.data_model.validation.rules.typed_view import TypedConfigView

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID"),
]

COVER = "sites[0].properties.land_cover"
FRACTIONS = {
    f"{COVER}.{name}.sfr": share
    for name, share in {
        "paved": 0.4,
        "bldgs": 0.3,
        "evetr": 0.0,
        "dectr": 0.1,
        "grass": 0.2,
        "bsoil": 0.0,
        "water": 0.0,
    }.items()
}


CODE = "land_cover.soil_shallow"
MEANING = "The soil below a surface is shallower than 100 mm."


@pytest.fixture
def shallow_soil(monkeypatch):
    """Declare a rule, with a code of its own, that no other file names."""
    monkeypatch.setattr(RulesRegistry, "rules", dict(RulesRegistry.rules))
    monkeypatch.setattr(
        RulesRegistry, "rule_metadata", dict(RulesRegistry.rule_metadata)
    )

    @RulesRegistry.add_rule(
        "soil_not_shallow",
        title="Soil deep enough",
        category="LAND_COVER",
        blocking_class="advisory",
        reads=property_paths("land_cover.<land>.sfr"),
        judges_alone=property_paths("land_cover.<land>.soil_depth"),
        waits_for=per_surface("sfr", "soil_depth"),
        own_codes={CODE: MEANING},
    )
    def check(context):
        """Warn about shallow soil."""
        return [
            ValidationResult(
                status="WARNING",
                category="LAND_COVER",
                parameter=f"land_cover.{name}.soil_depth",
                site_index=site.index,
                message="Shallow soil",
                code=CODE,
            )
            for site in context.view.sites
            for name in NON_WATER_SURFACE_NAMES
            if (site.index, name) not in context.blocked_instances
            and site.land_cover[name]["soil_depth"]["value"] < 100
        ]

    yield "soil_not_shallow"
    problem_codes._CODES.pop(CODE, None)
    problem_codes._OWNERS.pop(CODE, None)


def _found(edits, rule_id):
    report = validate_config(sample_with({**FRACTIONS, **edits}))
    return {
        (issue.yaml_path, issue.code, issue.severity)
        for issue in report.issues
        if issue.rule_id == rule_id and issue.code == CODE
    }


def test_one_block_is_all_that_a_new_rule_needs(shallow_soil) -> None:
    depth = "{}.{}.soil_depth".format
    everywhere = {depth(COVER, name): {"value": 50.0} for name in ("paved", "grass")}
    expected = {(path, CODE, "WARNING") for path in everywhere}

    assert _found({}, shallow_soil) == set()
    assert _found(everywhere, shallow_soil) == expected
    assert problem_codes.PROBLEM_CODES[CODE] == MEANING
    assert RulesRegistry.get_metadata(shallow_soil).codes == (CODE,)

    # A refused fraction holds back its own surface, not the other one.
    paved = f"{COVER}.paved.sfr"
    found = _found({**everywhere, paved: "wide"}, shallow_soil)
    assert found == {(depth(COVER, "grass"), CODE, "WARNING")}


def test_a_code_is_declared_once(shallow_soil) -> None:
    before = dict(problem_codes.PROBLEM_CODES)
    RuleMetadata(shallow_soil, own_codes={CODE: MEANING})
    declared = RulesRegistry.get_metadata(shallow_soil)
    assert replace(declared, title="Deep soil").codes == declared.codes
    shared = "value.out_of_range"
    for reason, declared in {
        "already has another meaning": {"own_codes": {CODE: "Something else."}},
        "is in the table": {"own_codes": {shared: before[shared]}},
        "unknown problem code.*own_codes of its rule": {"codes": ("no.such_code",)},
    }.items():
        with pytest.raises(ValueError, match=reason):
            RuleMetadata(shallow_soil, **declared)
    for declared in ({"own_codes": {CODE: MEANING}}, {"codes": (CODE,)}):
        with pytest.raises(ValueError, match="'soil_not_shallow' introduces"):
            RuleMetadata("another_rule", **declared)
    with pytest.raises(ValueError, match="invalid fix kind"):
        RuleMetadata("probe", own_codes={"new.code": "New."}, fix="magic")
    assert before == problem_codes.PROBLEM_CODES


@pytest.mark.parametrize("paths", ["z", ("z", "sites.*.properties.zz"), ["z"]])
def test_a_rule_waits_for_paths_it_reads(paths) -> None:
    """A missing comma or a misspelt path would switch the hold-back off.

    ``test_validator_field_reads.py`` finds a misspelt field in ``per_surface``
    and ``per_site``.
    """
    with pytest.raises(ValueError, match="waits_for must be a tuple of paths"):
        RuleMetadata("probe", reads=("z", "zz"), waits_for=paths)


def test_a_rule_that_needs_values_names_no_options() -> None:
    """The fields say which options ask for them; a second list could disagree."""
    needs = ("sites.*.properties.lambda_c",)
    RuleMetadata("probe", needs=needs)
    with pytest.raises(ValueError, match="switch_paths"):
        RuleMetadata("probe", needs=needs, switch_paths=("model.physics.snow",))


_READS = property_paths("land_cover.{paved,evetr}.sfr", "z")


def _parts(**declared):
    reads = declared.pop("reads", _READS)
    site = sample_with(FRACTIONS)
    site["sites"].append(site["sites"][0])
    view = TypedConfigView.from_mapping(site)
    return dict(parts_of(RuleMetadata("probe", reads=reads, **declared), view))


def test_what_a_rule_waits_for() -> None:
    def where(index, *paths):
        return tuple(f"sites.{index}.properties.{path}" for path in paths)

    all_reads = ("land_cover.paved.sfr", "land_cover.evetr.sfr", "z")
    assert _parts() == {(i, "site"): where(i, *all_reads) for i in (0, 1)}
    assert _parts(waits_for=()) == {(0, "site"): (), (1, "site"): ()}
    snow = "model.physics.snow_use"
    some = (snow, *property_paths("land_cover"))
    assert _parts(reads=(snow, *_READS), waits_for=some) == {
        (i, "site"): (snow, *where(i, "land_cover")) for i in (0, 1)
    }
    assert _parts(reads=("model.control.tstep",)) == {
        (0, "global"): ("model.control.tstep",)
    }

    # Evergreen trees and bare soil have no area here.
    with_area = ("paved", "bldgs", "dectr", "grass")
    assert _parts(waits_for=per_surface("sfr", "soil_depth")) == {
        (i, name): where(i, f"land_cover.{name}.sfr", f"land_cover.{name}.soil_depth")
        for i in (0, 1)
        for name in with_area
    }
    assert set(_parts(waits_for=per_surface("soil_depth"))) == {
        (i, name) for i in (0, 1) for name in (*with_area, "evetr", "bsoil")
    }
    chosen = per_surface(
        "sfr",
        surfaces=("bsoil", "water"),
        skip_without_area=False,
        other_fields={"water": ("waterdist",)},
    )
    assert _parts(waits_for=chosen) == {
        (i, name): where(i, f"land_cover.{name}.{field}")
        for i in (0, 1)
        for name, field in (("bsoil", "sfr"), ("water", "waterdist"))
    }

    def halves(site, _view):
        yield "low", property_paths("z")
        if site.index:
            yield "high", ("sites.*.name", "model.control.tstep")

    assert _parts(waits_for=per_site(halves)) == {
        (0, "low"): where(0, "z"),
        (1, "low"): where(1, "z"),
        (1, "high"): ("model.control.tstep",),
    }


_HEAT = "model.physics.storage_heat"
_DEPTH = property_paths("land_cover.{paved,evetr}.soil_depth")
_SLOPE = property_paths("land_cover.paved.ohm_coef.summer_dry.a1")


def test_a_rule_that_needs_values_waits_for_what_decides_that() -> None:
    """The fields say when they are needed; the rule does not repeat it."""

    def fraction(index, name):
        return f"sites.{index}.properties.land_cover.{name}.sfr"

    depths = {
        (i, f"sites.*.properties.land_cover.{name}.sfr"): (fraction(i, name),)
        for i in (0, 1)
        for name in ("paved", "evetr")
    }
    assert _parts(needs=_DEPTH) == depths
    heat = {
        (i, f"{_HEAT} and sites.*.properties.land_cover.paved.sfr"): (
            _HEAT,
            fraction(i, "paved"),
        )
        for i in (0, 1)
    }
    needs = (*_DEPTH, *_SLOPE)
    assert _parts(needs=needs) == {**depths, **heat}
    assert _parts(waits_for=what_decides(needs, apart_from=(_HEAT,))) == depths
    assert RuleMetadata("probe", needs=needs, judges_alone=("z",)).judges_alone == (
        "z",
        *needs,
    )


@pytest.mark.usefixtures("shallow_soil")
def test_a_rule_asks_only_for_what_is_needed() -> None:
    @RulesRegistry.add_rule(
        "depth_given",
        reads=property_paths("land_cover.{paved,evetr}.sfr"),
        needs=_DEPTH,
        own_codes={"land_cover.no_depth": "The soil has no depth."},
    )
    def check(context):
        """Name every depth that is needed."""
        return [
            ValidationResult(
                status="WARNING",
                category="LAND_COVER",
                parameter=f"land_cover.{name}.soil_depth",
                site_index=site.index,
                message="No depth",
                code="land_cover.no_depth",
            )
            for site in context.view.sites
            for name in ("paved", "evetr")
            if context.needs(
                f"{COVER}.{name}.soil_depth".replace("[0]", f"[{site.index}]")
            )
        ]

    def named(edits):
        report = validate_config(sample_with({**FRACTIONS, **edits}))
        return {
            issue.yaml_path.removeprefix(f"{COVER}.").removesuffix(".soil_depth")
            for issue in report.issues
            if issue.code == "land_cover.no_depth"
        }

    paved, evergreen = f"{COVER}.paved.sfr", f"{COVER}.evetr.sfr"
    try:
        assert named({}) == {"paved"}
        assert named({paved: 0.3, evergreen: 0.1}) == {"paved", "evetr"}
        assert named({paved: 0.0, f"{COVER}.bsoil.sfr": 0.4}) == set()
        # A refused fraction holds back its own surface only.
        assert named({paved: 1.5, evergreen: 0.1}) == {"evetr"}
        assert named({paved: "wide", evergreen: 0.1}) == {"evetr"}
        # Beside a misspelt name the model holds the default fraction.
        misspelt = {paved: ..., f"{COVER}.paved.sfrr": 0.4, evergreen: 0.1}
        assert named(misspelt) == {"evetr"}
    finally:
        problem_codes._CODES.pop("land_cover.no_depth", None)
        problem_codes._OWNERS.pop("land_cover.no_depth", None)


_NOT_NEEDED = ("not_applicable", ())
_NO_PLANTS = {
    f"{COVER}.{name}.sfr": float(name == "paved")
    for name in ("paved", "bldgs", "evetr", "dectr", "grass", "bsoil", "water")
}


@pytest.mark.parametrize(
    ("rule", "edits", "expected"),
    [
        ("snow_engine_inputs_present", {"model.physics.snow": None}, "snow"),
        ("ohm_coefficients_present", {_HEAT: None}, "storage_heat"),
        ("co2_parameters_present", {"model.physics.emissions": None}, "emissions"),
        ("co2_parameters_present", {"model.physics.emissions": 0}, None),
        # Method 45 needs some values of absent plants too: not of this rule.
        (
            "biogenic_co2_inputs_present",
            {**_NO_PLANTS, "model.physics.emissions": 45},
            None,
        ),
    ],
)
def test_an_open_need_is_held_back_and_a_missing_one_does_not_apply(
    rule, edits, expected
) -> None:
    report = validate_config(sample_with(edits)).to_dict()
    record = next(r for r in report["rule_evaluations"] if r["rule_id"] == rule)
    assert (record["status"], tuple(record.get("blocked_by") or ())) == (
        _NOT_NEEDED if expected is None else ("blocked", (f"model.physics.{expected}",))
    )


def _records(config) -> dict:
    report = validate_config(config).to_dict()
    return {record["rule_id"]: record for record in report["rule_evaluations"]}


def test_sites_without_a_list_leave_every_need_open() -> None:
    config = sample_with({
        "model.physics.snow": "enabled",
        "model.physics.emissions": 45,
    })
    config["sites"] = config["sites"][0]
    records = _records(config)
    found = {
        name: records[name]["status"]
        for name, meta in RulesRegistry.rule_metadata.items()
        if meta.needs
    }
    assert len(found) >= 6 and "not_applicable" not in found.values()
    assert records["snow_engine_inputs_present"]["blocked_by"] == ["sites"]


def test_a_need_of_a_later_site_only_is_reported() -> None:
    config = sample_with(_NO_PLANTS)
    second = sample_with({"sites[0].properties.conductance.g_max": None})["sites"][0]
    config["sites"].append({**second, "gridiv": 2})
    assert _records(config)["conductance_parameters_present"]["issue_count"] == 1
