"""What a file still says of a surface that the site does not have (gh#3583).

Such values are often left over from an example. Where the run does not read them,
neither the present functions nor the rules may stop the file for them. Where the
run reads them all the same, both still do.
"""

from edited_sample import sample_for
import pytest

from supy.data_model.validation import engine

pytestmark = [pytest.mark.unit, pytest.mark.cfg, pytest.mark.contract("C-VALID")]

COVER = "land_cover."
SPARTACUS = {"net_radiation": {"spartacus": {"ldown": "air"}}, "storage_heat": "ehc"}
SHARES = {"to_paved": 0.7, "to_grass": 0.7, "to_soilstore": 0.1}
SHARES_OF_ALL = {
    **SHARES,
    **dict.fromkeys(("to_bldgs", "to_dectr", "to_bsoil", "to_water"), 0.0),
}
WITHOUT_BUILDINGS = {f"{COVER}paved.sfr": 0.81, f"{COVER}bldgs.sfr": 0}
WITHOUT_DECIDUOUS = {f"{COVER}paved.sfr": 0.45, f"{COVER}dectr.sfr": 0}
WITH_EVERGREEN = {f"{COVER}paved.sfr": 0.33, f"{COVER}evetr.sfr": 0.1}
SWAPPED_POROSITY = {
    f"{COVER}dectr.porosity_min_deciduous": 0.8,
    f"{COVER}dectr.porosity_max_deciduous": 0.2,
}

# The sample has no evergreen trees.
# What is wrong, how the surface goes, how it comes, and the check that speaks.
NOT_READ = {
    "evergreen trees above the layers": (
        {**SPARTACUS, f"{COVER}evetr.height_evergreen_tree": 500},
        {},
        WITH_EVERGREEN,
        "spartacus_geometry",
    ),
    "deciduous trees above the layers": (
        {**SPARTACUS, f"{COVER}dectr.height_deciduous_tree": 500},
        WITHOUT_DECIDUOUS,
        {},
        "spartacus_geometry",
    ),
    "buildings above the layers": (
        {**SPARTACUS, f"{COVER}bldgs.bldgh": 50},
        WITHOUT_BUILDINGS,
        {},
        "spartacus_geometry",
    ),
    "too many shares of water": (
        {f"{COVER}evetr.waterdist": SHARES_OF_ALL},
        {},
        WITH_EVERGREEN,
        "water_distribution_routing",
    ),
    "porosity limits swapped": (
        SWAPPED_POROSITY,
        WITHOUT_DECIDUOUS,
        {},
        "deciduous_porosity_range",
    ),
}

# The run reads these also at a site without buildings.
READ = {
    "a fraction of a layer above 1": (
        {**SPARTACUS, "vertical_layers.building_frac": [1.4, 0.4, 0.2]},
        "vertical_layer_dimensions",
    ),
    "no surface of buildings with DyOHM": (
        {"storage_heat": "dyohm", "lambda_c": 0},
        "dyohm_storage_inputs",
    ),
    "observed storage heat with SPARTACUS": (
        {**SPARTACUS, "storage_heat": "observed"},
        "option_dependencies",
    ),
}


@pytest.fixture(params=["functions", "graph"], autouse=True)
def _each_system(request, monkeypatch):
    monkeypatch.setenv("SUEWS_VALIDATOR", request.param)


def _errors(changes, mode):
    result = engine.ValidationEngine().validate(sample_for(changes), mode=mode)
    return [finding for finding in result.findings if finding["severity"] == "ERROR"]


def _stopped_by(changes, mode="dev") -> set[str]:
    return {finding["rule_id"] for finding in _errors(changes, mode)}


@pytest.mark.parametrize("case", NOT_READ)
def test_a_value_that_the_run_does_not_read_stops_no_file(case):
    wrong, absent, present, check = NOT_READ[case]
    assert not _stopped_by({**wrong, **absent})
    assert check in _stopped_by({**wrong, **present})


@pytest.mark.parametrize("case", READ)
def test_a_value_that_the_run_reads_still_stops_the_file(case):
    wrong, check = READ[case]
    assert check in _stopped_by({**wrong, **WITHOUT_BUILDINGS})


def test_a_tree_that_is_there_counts_beside_one_that_is_not():
    tall = f"{COVER}dectr.height_deciduous_tree"
    left_over = {f"{COVER}evetr.height_evergreen_tree": 500}
    assert not _stopped_by({**SPARTACUS, **left_over})
    assert "spartacus_geometry" in _stopped_by({**SPARTACUS, **left_over, tall: 35.5})


@pytest.mark.parametrize("left_over", [13, 500])
@pytest.mark.parametrize(
    "above",
    [
        {
            "vertical_layers.veg_frac": [0.02, 0.02, 0.02],
            "vertical_layers.veg_scale": [10, 10, 10],
        },
        {"vertical_layers.veg_scale": [10, 10, 10]},
    ],
    ids=["fraction", "scale"],
)
def test_a_tree_that_is_not_there_hides_no_vegetation_above_those_that_are(
    left_over, above
):
    trees = {
        **SPARTACUS,
        f"{COVER}evetr.height_evergreen_tree": left_over,
        f"{COVER}dectr.height_deciduous_tree": 13,
    }
    assert not _stopped_by(trees)
    assert "spartacus_geometry" in _stopped_by({**trees, **above})


# The last one is from the text of the issue (gh#3583), the others are from a reader
# who had only that text. The reader took equal limits of the porosity to be fine, as the
# text then said "above"; the check has always refused them, and the text now says so.
EXAMPLES = {
    "buildings as high as the layers": (
        {**SPARTACUS, f"{COVER}bldgs.bldgh": 35},
        None,
    ),
    "buildings just above the layers": (
        {**SPARTACUS, f"{COVER}bldgs.bldgh": 35.5},
        "spartacus_geometry",
    ),
    "no buildings, a height above the layers": (
        {**SPARTACUS, **WITHOUT_BUILDINGS, f"{COVER}bldgs.bldgh": 50},
        None,
    ),
    "both kinds of trees, one above the layers": (
        {
            **SPARTACUS,
            f"{COVER}dectr.sfr": 0.01,
            f"{COVER}evetr.sfr": 0.01,
            f"{COVER}evetr.height_evergreen_tree": 40,
        },
        "spartacus_geometry",
    ),
    "an absent tree as high as the layers, and vegetation up to there": (
        {
            **SPARTACUS,
            f"{COVER}evetr.height_evergreen_tree": 35,
            "vertical_layers.veg_frac": [0.02, 0.02, 0.02],
            "vertical_layers.veg_scale": [10, 10, 10],
        },
        None,
    ),
    "equal limits of the porosity": (
        {
            f"{COVER}dectr.porosity_min_deciduous": 0.6,
            f"{COVER}dectr.porosity_max_deciduous": 0.6,
        },
        "deciduous_porosity_range",
    ),
    "shares of a present surface below 1": (
        {f"{COVER}paved.waterdist.to_runoff": 0.9},
        "water_distribution_routing",
    ),
    "shares of an absent surface above 1": (
        {f"{COVER}bsoil.waterdist.to_paved": 0.5},
        None,
    ),
    "one share of an absent surface above 1": (
        {f"{COVER}bsoil.waterdist.to_soilstore": 1.2},
        "pydantic_model",
    ),
    "a fraction of buildings above 1 without buildings": (
        {
            **SPARTACUS,
            **WITHOUT_BUILDINGS,
            "vertical_layers.building_frac": [1.2, 0.269, 0.0409],
        },
        "vertical_layer_dimensions",
    ),
    "observed storage heat with SPARTACUS without buildings": (
        {**SPARTACUS, "storage_heat": "observed", **WITHOUT_BUILDINGS},
        "option_dependencies",
    ),
    "trees that end with the layers": (
        {
            **SPARTACUS,
            f"{COVER}dectr.height_deciduous_tree": 35,
            "vertical_layers.veg_frac": [0.02, 0.02, 0.02],
            "vertical_layers.veg_scale": [10, 10, 10],
        },
        None,
    ),
}


@pytest.mark.parametrize("example", EXAMPLES)
def test_the_examples_for_the_issue_hold(example):
    changes, check = EXAMPLES[example]
    stopped = _stopped_by(changes, mode="public")
    assert check in stopped if check else not stopped


def test_the_height_of_buildings_is_no_matter_of_the_layers_without_spartacus():
    # Only the forcing height, which is below these buildings, stops the file.
    changes = {f"{COVER}bldgs.bldgh": 50}
    assert _stopped_by(changes, mode="public") == {"forcing_height"}


@pytest.mark.parametrize(
    ("changes", "code", "facts"),
    [
        (
            {**SPARTACUS, f"{COVER}dectr.height_deciduous_tree": 35.5},
            "spartacus.height_exceeds_domain",
            ("35.5", "vertical_layers"),
        ),
        (SWAPPED_POROSITY, "value.wrong_order", ("0.8", "0.2")),
    ],
    ids=["height", "porosity"],
)
def test_the_message_gives_what_the_issue_asks_for(changes, code, facts):
    (error,) = _errors(changes, mode="public")
    assert error["code"] == code
    assert all(fact in error["message"] for fact in facts), error["message"]
