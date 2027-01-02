"""Physics options are written by name; the converter names old codes (gh#2913).

A configuration file or mapping gives each physics option by its written form
(``stability: CN98``). A numeric code is refused with a message that shows the
form to write and names the converter, and the converter writes the names for
every code of every published schema. The model itself, ``df_state`` and Python
construction still hold the codes.
"""

import copy
from importlib.resources import files
from pathlib import Path
import re

import jsonschema
import pytest
from quick_yaml import read_yaml
import yaml

from supy.data_model.configuration.migration import SchemaMigrator
from supy.data_model.configuration.publisher import generate_json_schema
from supy.data_model.configuration.version import (
    CURRENT_SCHEMA_VERSION,
    SCHEMA_VERSIONS,
)
from supy.data_model.core import SUEWSConfig
from supy.data_model.core.model import ModelPhysics
from supy.data_model.core.physics_families import (
    MODEL_PHYSICS_ENUM_FIELDS,
    STEBBS_PHYSICS_ENUM_FIELDS,
)
import supy.data_model.core.physics_written as written
from supy.data_model.validation import validate_config
from supy.suews_sim import SUEWSSimulation
from supy.util.converter.yaml_upgrade import (
    reads_water_use_volume,
    to_current_schema,
    upgrade_yaml,
)

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-MIGRATE", "C-STRICT", "C-SAVE"),
]

FORMS = written.WRITTEN_FORMS
REFUSED = {("storage_heat", 3), ("storage_heat", 4)}  # AnOHM, ESTM
CASES = [
    pytest.param(field, code, id=f"{field}-{code}")
    for field, forms in FORMS.items()
    for code in forms
    if (field, code) not in REFUSED
]
REF = {"desc": "site survey"}
RELEASES = Path(__file__).resolve().parents[1] / "fixtures" / "release_configs"


def _document(field, value, label=CURRENT_SCHEMA_VERSION):
    """A document that gives only *field*, in the block it belongs to."""
    block = {field: value}
    if field in STEBBS_PHYSICS_ENUM_FIELDS:
        block = {"stebbs": block}
    return {"schema_version": label, "model": {"physics": block}}


def _code(physics, field):
    """The code *physics* (a mapping or model) holds for *field*."""
    if not isinstance(physics, ModelPhysics):
        physics = ModelPhysics(**physics)
    owner = physics.stebbs if field in STEBBS_PHYSICS_ENUM_FIELDS else physics
    value = getattr(owner, field)
    return int(getattr(value, "value", value))


@pytest.fixture
def sample():
    text = files("supy").joinpath("sample_data", "sample_config.yml").read_text(encoding="utf-8")
    return read_yaml(text)


def _set(document, field, value):
    physics = document["model"]["physics"]
    owner = physics["stebbs"] if field in STEBBS_PHYSICS_ENUM_FIELDS else physics
    if field == "snow_use":
        owner.pop("snow", None)
    if field == "laimethod":
        owner.pop("leaf_area_index", None)
    if field == "ohm_inc_qf":
        owner["storage_heat"] = "dyohm"  # ``ohm`` holds the choice itself
    owner[field] = value


# -- The converter -------------------------------------------------------------


@pytest.mark.parametrize(("field", "code"), CASES)
def test_converted_code_selects_the_same_option(field, code):
    """Every code of every option converts to a name that reads as that code."""
    for value in (code, {"value": code}, {"value": code, "ref": REF}):
        source = _document(field, value, "2026.6.dev32")
        before = copy.deepcopy(source)

        converted = to_current_schema(source).document

        assert source == before
        assert not written.find_numeric_option_codes(converted)
        physics = converted["model"]["physics"]
        assert _code(physics, field) == _code(before["model"]["physics"], field) == code
        if isinstance(value, dict) and "ref" in value:
            assert REF["desc"] in yaml.safe_dump(physics)


@pytest.mark.parametrize(
    "label",
    [v for v in SCHEMA_VERSIONS if v not in {"0.1", CURRENT_SCHEMA_VERSION}],
)
def test_every_published_schema_converts_every_code(label):
    """The dev33 step runs on the route from each published schema version."""
    source = "2026.6.5" if label == "2026.5" else None  # two shapes share 2026.5
    for field, forms in FORMS.items():
        for code in forms:
            # An older file with observed soil moisture converts only together
            # with its forcing (gh#2042), so that option is left out here.
            if (field, code) in REFUSED or (field == "soil_moisture" and code):
                continue
            # So does observed water use from before its forcing was in mm (gh#3632).
            if field == "water_use" and code and reads_water_use_volume(label):
                continue
            converted = to_current_schema(
                _document(field, {"value": code}, label), from_ver=source
            )
            physics = converted.document["model"]["physics"]
            assert not written.find_numeric_option_codes(converted.document), (
                field,
                code,
                physics,
            )
            assert _code(physics, field) == code, (field, code, physics)


@pytest.mark.parametrize(
    "path",
    [*sorted(RELEASES.glob("*.yml")), *sorted((RELEASES / "saved").glob("*.yml"))],
    ids=lambda p: f"{p.parent.name}-{p.stem}",
)
def test_release_configurations_convert_to_names(path, tmp_path):
    """The configurations each release shipped and saved leave no code behind."""
    target = tmp_path / "current.yml"
    upgrade_yaml(path, target, from_ver=path.stem)
    document = read_yaml(target.read_text(encoding="utf-8"))

    assert not written.find_numeric_option_codes(document)
    assert written.respell_options(document) == []


def test_converting_a_current_file_names_its_codes(sample, tmp_path):
    """The loader's message sends a current file with codes to the converter."""
    _set(sample, "stability", {"value": 4, "ref": REF})
    source = tmp_path / "coded.yml"
    source.write_text(yaml.safe_dump(sample, sort_keys=False), encoding="utf-8")
    target = tmp_path / "named.yml"

    upgrade_yaml(source, target)

    physics = read_yaml(target.read_text(encoding="utf-8"))["model"]["physics"]
    assert physics["stability"] == {"value": "BH71", "ref": REF}
    assert _code(SUEWSConfig.from_yaml(str(target)).model.physics, "stability") == 4


@pytest.mark.parametrize("label", ["2026.4", "2026.6.dev32", CURRENT_SCHEMA_VERSION],
                         ids=["release", "previous", "current"])
@pytest.mark.parametrize(
    ("field", "code", "name"),
    [
        ("stability", 0, "CN98"),
        ("stability", 1, "CN98"),
        ("roughness_length_momentum", 5, "macdonald"),
    ],
)
def test_reserved_code_is_left_for_its_author(label, field, code, name, tmp_path, capsys):
    """A reserved code has no name: the converter says so and the loader refuses it."""
    source = tmp_path / "reserved.yml"
    source.write_text(yaml.safe_dump(_document(field, code, label)), encoding="utf-8")
    target = tmp_path / "out.yml"

    upgrade_yaml(source, target)

    warning = next(
        line for line in capsys.readouterr().err.splitlines() if "WARNING" in line
    )
    assert f"model.physics.{field} is the reserved code {code}" in warning
    assert name in warning
    converted = read_yaml(target.read_text(encoding="utf-8"))
    assert converted["model"]["physics"][field] == code
    report = validate_config(converted, mode="dev")
    [issue] = [i for i in report.errors if i.yaml_path == f"model.physics.{field}"]
    assert f"{field}={code}" in issue.message


def test_converter_writes_no_file_for_a_reserved_code(sample, tmp_path, capsys):
    """In a complete file the check of the result stops at the reserved code."""
    _set(sample, "stability", 0)
    source = tmp_path / "reserved.yml"
    source.write_text(yaml.safe_dump(sample, sort_keys=False), encoding="utf-8")
    target = tmp_path / "out.yml"

    with pytest.raises(Exception, match="stability=0"):
        upgrade_yaml(source, target)

    assert "model.physics.stability is the reserved code 0" in capsys.readouterr().err
    assert not target.exists()


def test_schema_migrate_names_the_codes_of_a_current_file(sample):
    _set(sample, "stability", 4)
    migrated = SchemaMigrator().migrate(sample, to_version=CURRENT_SCHEMA_VERSION)
    assert migrated["model"]["physics"]["stability"] == "BH71"


@pytest.mark.parametrize(
    ("field", "given", "expected"),
    [
        (
            "net_radiation",
            {"narp": {"value": 3, "ref": REF}, "ref": {"desc": "beside"}},
            {"narp": {"ldown": "air"}, "ref": REF},
        ),
        (
            "storage_heat",
            {"ohm": {"include_qf": 0, "ref": REF}, "ref": {"desc": "beside"}},
            {"ohm": {"include_qf": False}, "ref": REF},
        ),
    ],
)
def test_second_ref_of_a_code_is_reported(field, given, expected):
    """The written form holds one ref: a code keeps the inner one and says so."""
    document = _document(field, given)
    [report] = written.surplus_option_refs(document)
    assert "'beside'" in report
    written.respell_options(document)
    assert document["model"]["physics"][field] == expected


@pytest.mark.parametrize(
    ("field", "given"),
    [
        ("net_radiation", {"narp": {"ldown": "air", "ref": REF}, "ref": REF}),
        ("storage_heat", {"ohm": {"include_qf": True, "ref": REF}, "ref": REF}),
    ],
)
def test_named_option_keeps_both_refs(field, given):
    document = _document(field, copy.deepcopy(given))
    assert written.surplus_option_refs(document) == []
    assert written.respell_options(document) == []
    assert document["model"]["physics"][field] == given


def test_no_ohm_choice_is_lost_when_the_two_options_fold():
    """``ohm_inc_qf`` folds under ``ohm`` and stays flat for any other method."""
    ohm = {"storage_heat": {"value": 1}, "ohm_inc_qf": {"value": 1}}
    dyohm = {"storage_heat": {"value": 6}, "ohm_inc_qf": {"value": 1}}
    for physics in (ohm, dyohm):
        written.respell_options({"model": {"physics": physics}})

    assert ohm == {"storage_heat": {"ohm": {"include_qf": True}}}
    assert dyohm == {
        "storage_heat": "dyohm",
        "ohm_inc_qf": "include",
    }


# -- The loader ----------------------------------------------------------------


@pytest.mark.parametrize("wrapped", [False, True], ids=["bare", "wrapped"])
@pytest.mark.parametrize("field", list(FORMS))
def test_loader_refuses_a_code(sample, field, wrapped, tmp_path):
    """Both layouts are refused, with the name to write and the converter."""
    code = max(c for c in FORMS[field] if (field, c) not in REFUSED)
    _set(sample, field, {"value": code} if wrapped else code)
    path = tmp_path / "coded.yml"
    path.write_text(yaml.safe_dump(sample, sort_keys=False), encoding="utf-8")

    for load in (
        lambda: SUEWSConfig.from_yaml(str(path)),
        lambda: SUEWSConfig.from_dict(copy.deepcopy(sample)),
    ):
        with pytest.raises(ValueError, match="codes are no longer read") as error:
            load()
        message = str(error.value)
        assert f"{field}: {code}" in message
        assert written.as_yaml(FORMS[field][code]) in message
        assert "`suews convert`" in message


def test_loader_names_every_code_at_once(sample):
    _set(sample, "stability", 3)
    _set(sample, "setpoint", {"value": 2})
    with pytest.raises(ValueError, match="codes are no longer read") as error:
        SUEWSConfig.from_dict(sample)
    assert "model.physics.stability: 3 -> `stability: CN98`" in str(error.value)
    assert "model.physics.stebbs.setpoint: 2 -> `setpoint: scheduled`" in str(
        error.value
    )


@pytest.mark.parametrize("key", ["include_qf", "ohm_inc_qf", "ohmincqf"])
@pytest.mark.parametrize(
    "value", [1, {"value": 1}, "1"], ids=["bare", "wrapped", "quoted"]
)
def test_loader_refuses_a_code_under_ohm(sample, key, value):
    """Every spelling of the heat-release switch under ``ohm`` is checked."""
    sample["model"]["physics"]["storage_heat"] = {"ohm": {key: value}}
    sample["model"]["physics"].pop("ohm_inc_qf", None)
    with pytest.raises(ValueError, match=rf"storage_heat\.ohm\.{key}: 1 -> "):
        SUEWSConfig.from_dict(sample)


def test_number_too_large_for_a_float_is_no_code(sample):
    _set(sample, "stability", 10**400)
    with pytest.raises(ValueError, match="stability"):
        SUEWSConfig.from_dict(sample)


@pytest.mark.parametrize("inner", [{"value": 1001}, {"value": "3"}])
def test_family_message_gives_the_forms_to_write(inner):
    """A family tag without one of its options is answered with names, not codes."""
    with pytest.raises(ValueError, match="does not name one of its options") as error:
        ModelPhysics(net_radiation={"narp": inner})
    assert "`net_radiation: {narp: {ldown: air}}`" in str(error.value)


@pytest.mark.parametrize(
    ("field", "refused"),
    [("stability", "not_used"), ("storage_heat", "anohm"), ("storage_heat", "estm")],
)
def test_unknown_name_message_lists_only_names_the_model_takes(field, refused):
    with pytest.raises(ValueError, match="valid names") as error:
        ModelPhysics(**{field: "nonsense"})
    assert f"'{refused}'" not in str(error.value)


def test_unknown_net_radiation_name_shows_the_forms_to_write(sample):
    """An unknown name or code lists YAML values that select the stated options."""
    _set(sample, "net_radiation", "not_a_scheme")
    report = validate_config(sample, mode="public", forcing="off")
    (error,) = [
        e for e in report.errors if e.yaml_path == "model.physics.net_radiation"
    ]
    assert error.code == "scheme.unknown_name"
    with pytest.raises(ValueError, match="unknown scheme name") as refused:
        SUEWSConfig.from_dict(sample)
    with pytest.raises(
        ValueError, match="got 999, which is not one of its options"
    ) as unknown_code:
        ModelPhysics(net_radiation=999)

    listed = re.findall(r"`([^`]+)`", error.message)
    assert "observed" in listed
    assert "{narp: {ldown: air}}" in listed
    assert "{narp: {ldown: air, variant: surface}}" in listed
    assert "{narp: {ldown: air, variant: zenith}}" in listed
    assert "{spartacus: {ldown: air}}" in listed
    for message in (error.message, str(refused.value), str(unknown_code.value)):
        assert "ldown_" not in message
        assert "Orthogonal decomposed mappings" not in message
        assert re.findall(r"`([^`]+)`", message) == listed

    forms = [read_yaml(text) for text in listed]
    assert {
        _code({"net_radiation": form}, "net_radiation"): form for form in forms
    } == written.readable_forms("net_radiation")


def test_message_names_the_version_option_for_an_unlabelled_file(sample):
    """``suews convert`` needs ``--from`` when the file has no schema version."""
    sample.pop("schema_version", None)
    _set(sample, "stability", 3)
    with pytest.raises(ValueError, match="suews convert --from VERSION"):
        SUEWSConfig.from_dict(sample)


def test_unknown_name_under_an_older_key_is_reported_once(sample):
    """The model check and the switch check give one finding, at the file's key."""
    sample["model"]["physics"].pop("snow", None)
    sample["model"]["physics"]["snow_use"] = "sometimes"
    report = validate_config(sample, mode="dev", forcing="off")
    paths = [i.yaml_path for i in report.errors if "snow" in (i.yaml_path or "")]
    assert paths == ["model.physics.snow_use"]


def test_validate_reports_each_code(sample):
    """``validate_config`` gives one finding per code, at the option's path."""
    _set(sample, "stability", 3)
    _set(sample, "setpoint", {"value": 2})

    report = validate_config(sample, mode="dev", forcing="off")

    assert not report.is_valid
    found = [f for f in report.findings if "no longer read" in f["message"]]
    assert {f["yaml_path"] for f in found} == {
        "model.physics.stability",
        "model.physics.stebbs.setpoint",
    }
    assert {f["code"] for f in found} == {"scheme.unknown_name"}
    assert len(found) == 2


@pytest.mark.parametrize(
    ("field", "value", "refused"),
    [
        ("snow", True, False),
        ("snow", False, False),
        ("same_albedo_wall", False, False),
        ("control_ehc_stability", False, False),
        ("control_ehc_stability", True, True),
        ("water_use", True, True),
        ("soil_moisture", False, True),
    ],
)
def test_boolean_is_read_only_where_it_is_the_options_own_state(
    field, value, refused
):
    """YAML reads an unquoted ``off`` as false; elsewhere it stands for a code."""
    block = {field: value}
    if field in STEBBS_PHYSICS_ENUM_FIELDS:
        block = {"stebbs": block}
    found = written.find_numeric_option_codes({"model": {"physics": block}})
    assert bool(found) is refused


def test_older_file_with_codes_still_loads(sample):
    """A file labelled with an older schema is converted in memory, as before."""
    sample["schema_version"] = "2026.6.dev32"
    _set(sample, "stability", 4)
    assert _code(SUEWSConfig.from_dict(sample).model.physics, "stability") == 4


# -- Saved configurations --------------------------------------------------------


def test_saved_configuration_names_its_options(sample, tmp_path):
    """``to_yaml`` writes names, and the file reads back as the same options."""
    config = SUEWSConfig.from_dict(sample)
    path = tmp_path / "saved.yml"
    config.to_yaml(str(path))

    saved = read_yaml(path.read_text(encoding="utf-8"))
    assert not written.find_numeric_option_codes(saved)
    reloaded = SUEWSConfig.from_yaml(str(path))
    for name in (*MODEL_PHYSICS_ENUM_FIELDS, *STEBBS_PHYSICS_ENUM_FIELDS):
        assert _code(reloaded.model.physics, name) == _code(config.model.physics, name)


def test_update_config_takes_names_and_refuses_codes():
    sim = SUEWSSimulation.from_sample_data()
    sim.update_config({"model": {"physics": {"stability": "BH71"}}})
    assert _code(sim.config.model.physics, "stability") == 4
    with pytest.raises(ValueError, match="codes are no longer read") as error:
        sim.update_config({"model": {"physics": {"stability": 3}}})
    assert "suews convert" not in str(error.value)  # a patch is no file to convert
    assert _code(sim.config.model.physics, "stability") == 4


def test_update_config_converts_a_mapping_with_an_older_label(sample):
    sim = SUEWSSimulation.from_sample_data()
    sample["schema_version"] = "2026.6.dev32"
    _set(sample, "stability", {"value": 4})
    sim.update_config(sample)
    assert _code(sim.config.model.physics, "stability") == 4


# -- The published JSON schema ---------------------------------------------------


@pytest.fixture(scope="module")
def named_schema():
    return jsonschema.Draft202012Validator(generate_json_schema())


@pytest.mark.parametrize(
    ("path", "value", "accepted"),
    [
        ("storage_heat", True, False),
        ("ohm_inc_qf", True, False),
        ("net_radiation", True, False),
        ("net_radiation", {"narp": {"ldown": True}}, False),
        ("net_radiation", {"narp": {"ldown": "air", "variant": True}}, False),
        ("net_radiation", {"spartacus": {"ldown": True}}, False),
        ("net_radiation", {"narp": {"ldown": "AIR", "variant": "standard"}}, True),
        ("net_radiation", {"forcing": {}}, True),
        ("kdown_split_method", {"constant": {"sw_dn_direct_frac": 0.45}}, True),
        ("emissions", {"value": True}, False),
        ("emissions", {"heat": True}, False),
        ("emissions", {"heat": False}, False),
        ("emissions", {"heat": 1}, False),
        ("emissions", {"heat": None}, False),
        ("emissions", {"heat": {"value": "J11"}}, False),
        ("emissions", {"heat": "J11", "co2": True}, False),
        ("emissions", {"heat": "J11", "co2": {"anthropogenic": True}}, False),
        (
            "emissions",
            {"heat": "J11", "co2": {"anthropogenic": "detailed", "biogenic": True}},
            False,
        ),
        (
            "emissions",
            {"heat": "J11", "co2": {"anthropogenic": "none", "biogenic": "none"}},
            True,
        ),
        ("leaf_area_index", {"value": False, "ref": REF}, False),
        ("stebbs.capacitance", False, False),
        ("stebbs.same_albedo_wall", {"value": True}, True),
        ("control_ehc_stability", True, False),
        ("control_ehc_stability", {"value": True}, False),
        ("control_ehc_stability", False, True),
        ("control_ehc_stability", {"value": False}, True),
        ("control_ehc_stability", {"value": 0}, False),
        ("control_ehc_stability", "relax", True),
        ("control_ehc_stability", "secant", True),
        ("snow", False, True),
        ("snow", {"value": True, "ref": REF}, True),
        ("snow_use", True, True),
        ("snow_use", {"value": 1}, False),
    ],
)
def test_json_schema_switch_states(sample, named_schema, path, value, accepted):
    """A boolean can name a switch state but cannot select a method."""
    keys = path.split(".")
    _set(sample, keys[-1], value)
    assert [list(e.path) for e in named_schema.iter_errors(sample)] == (
        [] if accepted else [["model", "physics", *keys]]
    )


def test_json_schema_offers_only_the_available_switch_states(named_schema):
    props = named_schema.schema["$defs"]["ModelPhysics"]["properties"]
    offered = props["control_ehc_stability"]["anyOf"][0]["enum"]
    assert offered == ["off", "relax", "secant", False]
    assert props["snow"]["anyOf"][0]["enum"] == ["disabled", "enabled", False, True]


@pytest.mark.parametrize(
    ("field", "value", "accepted"),
    [
        ("storage_heat", {"ohm": {"include_qf": True}}, True),
        ("storage_heat", {"ohm": {"include_qf": 1}}, False),
        ("storage_heat", {"ohm": {"include_qf": "1"}}, False),
        ("storage_heat", {"ohm": {"value": 1}}, False),
        ("net_radiation", {"narp": {"ldown": "air"}}, True),
        ("net_radiation", {"narp": {"value": 3}}, False),
        ("snow", "enabled", True),
        ("snow", 1, False),
    ],
)
def test_json_schema_refuses_codes_under_a_family_tag(sample, field, value, accepted):
    sample["model"]["physics"][field] = value
    errors = list(jsonschema.Draft7Validator(generate_json_schema()).iter_errors(sample))
    assert [list(e.path)[:3] for e in errors] == (
        [] if accepted else [["model", "physics", field]]
    )


def test_json_schema_describes_options_by_name():
    """Each description lists the written forms, and no refused or reserved code."""
    definitions = generate_json_schema()["$defs"]
    for model, fields in (
        ("ModelPhysics", MODEL_PHYSICS_ENUM_FIELDS),
        ("StebbsPhysics", STEBBS_PHYSICS_ENUM_FIELDS),
    ):
        for field in fields:
            text = definitions[model]["properties"][field]["description"]
            listed = re.findall(r"`([^`]+)` = ", text)
            if listed:
                assert set(listed) == {
                    written.option_text(field, code)
                    for code in FORMS[field]
                    if (field, code) not in REFUSED
                }
            assert not re.search(r"\d+ \(\w+\) = ", text)


def test_json_schema_lists_names_and_refuses_codes(sample):
    current = jsonschema.Draft7Validator(generate_json_schema())
    previous = jsonschema.Draft7Validator(generate_json_schema("2026.6.dev32"))
    current.validate(sample)
    _set(sample, "stability", {"value": 3})
    assert [list(e.path) for e in current.iter_errors(sample)] == [
        ["model", "physics", "stability"]
    ]
    stability = current.schema["$defs"]["ModelPhysics"]["properties"]["stability"]
    assert stability["anyOf"][0] == {"enum": ["hoegstrom", "CN98", "BH71"]}
    assert stability["default"] == "CN98"
    storage = current.schema["$defs"]["ModelPhysics"]["properties"]["storage_heat"]
    assert storage["anyOf"][0]["enum"] == [
        "observed", "ohm", "ehc", "dyohm", "stebbs", "dyohm_building",
    ]
    assert not [
        e
        for e in previous.iter_errors(_document("stability", {"value": 3}))
        if "stability" in e.path
    ]


#: Every option whose method a boolean used to choose, by its public key.
BOOLEAN_METHODS = [
    (key, flag)
    for field in MODEL_PHYSICS_ENUM_FIELDS
    for key in [{"laimethod": "leaf_area_index"}.get(field, field)]
    for flag in (False, True)
    if flag not in written._BOOLEAN_STATES.get(field, ())  # ruff: ignore[private-member-access]
    and int(flag) in written.readable_forms(field)
]


@pytest.mark.parametrize(
    ("key", "flag", "label"),
    [
        *((*option, CURRENT_SCHEMA_VERSION) for option in BOOLEAN_METHODS),
        # The label of the file makes no difference.
        ("emissions", True, "2026.6.dev33"),
        ("emissions", True, None),
    ],
)
def test_a_boolean_chooses_no_method(sample, key, flag, label):
    """Loading and checking refuse it and suggest no method (gh#3094)."""
    _set(sample, key, {"value": flag, "ref": REF} if flag else flag)
    sample["schema_version"] = label
    path = f"model.physics.{key}"

    with pytest.raises(ValueError, match="names no method") as refusal:
        SUEWSConfig.from_dict(sample)
    assert path in str(refusal.value)
    assert "suews convert" not in str(refusal.value)
    (finding,) = [f for f in validate_config(sample).errors if f.yaml_path == path]
    assert finding.code == "scheme.unknown_name"
    assert finding.suggested_value is None


@pytest.mark.parametrize("label", ["2026.6.dev33", "2026.6.dev39", CURRENT_SCHEMA_VERSION])
def test_a_boolean_is_not_converted_to_a_method(sample, label, tmp_path):
    """Each one is reported at its own path, and no file is written."""
    _set(sample, "emissions", True)
    _set(sample, "storage_heat", False)
    sample["schema_version"] = label
    source, target = tmp_path / "site.yml", tmp_path / "converted.yml"
    source.write_text(yaml.safe_dump(sample, sort_keys=False), encoding="utf-8")

    assert {finding.yaml_path for finding in validate_config(source).errors} >= {
        "model.physics.emissions",
        "model.physics.storage_heat",
    }
    with pytest.raises(ValueError, match="names no method"):
        upgrade_yaml(source, target)
    assert not target.exists()


@pytest.mark.parametrize(
    ("field", "entry"),
    [
        ("snow", False),
        ("control_ehc_stability", False),
        ("storage_heat", {"ohm": {"include_qf": True}}),
    ],
)
def test_a_boolean_still_turns_a_switch_on_or_off(sample, field, entry):
    _set(sample, field, entry)
    sample["schema_version"] = "2026.6.dev33"
    SUEWSConfig.from_dict(sample)


def test_a_file_from_before_the_names_still_converts(sample, tmp_path):
    """Before dev33 options were numbers, and ``true`` was read as 1."""
    _set(sample, "emissions", True)
    sample["schema_version"] = "2026.6.dev32"
    source, target = tmp_path / "site.yml", tmp_path / "converted.yml"
    source.write_text(yaml.safe_dump(sample, sort_keys=False), encoding="utf-8")
    upgrade_yaml(source, target)
    written = read_yaml(target.read_text(encoding="utf-8"))
    assert written["model"]["physics"]["emissions"] == {"heat": "L11"}


def test_an_update_with_a_boolean_method_is_refused():
    simulation = SUEWSSimulation.from_sample_data()
    for label in (None, "2026.6.dev33", CURRENT_SCHEMA_VERSION):
        update = {"schema_version": label, "model": {"physics": {"emissions": True}}}
        with pytest.raises(ValueError, match="names no method"):
            simulation.update_config(update)


def test_the_old_heat_storage_switch_takes_no_boolean_in_a_file_with_names(sample):
    """Before dev33 `ohm_inc_qf: true` was its code 1; since then it has names."""
    physics = sample["model"]["physics"]
    physics.update(storage_heat="ohm", ohm_inc_qf=True)
    sample["schema_version"] = "2026.6.dev33"
    with pytest.raises(ValueError, match="exclude, include"):
        SUEWSConfig.from_dict(sample)
