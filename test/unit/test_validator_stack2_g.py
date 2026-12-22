"""The read-only copy of a configuration that every rule reads, and its typed views."""

from __future__ import annotations

from dataclasses import FrozenInstanceError, dataclass
import datetime
from enum import Enum, IntEnum, StrEnum
from fractions import Fraction
from importlib.resources import files
import ipaddress
import math
from pathlib import Path, PurePosixPath
from types import MappingProxyType
from zoneinfo import ZoneInfo

import numpy as np
from pydantic import (
    BaseModel,
    PrivateAttr,
)
import pytest
import yaml

from supy.data_model.core.config import SUEWSConfig
from supy.data_model.validation.catalogue import (
    RulesRegistry,
    ValidationContext,
)
from supy.data_model.validation.engine import validate_config
from supy.data_model.validation.pipeline.document import (
    ConfigPatch,
    _read_instance_dict,
    deep_freeze,
    thaw_copy,
)
from supy.data_model.validation.rules import (
    ControlView,
    LandCoverView,
    PhysicsView,
    SiteView,
    SurfaceView,
    TypedConfigView,
    VerticalLayersView,
)

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID", "C-ERROR", "C-SCHEMA"),
]


def _load_sample_text() -> str:
    return (files("supy") / "sample_data" / "sample_config.yml").read_text(
        encoding="utf-8"
    )


def test_typed_config_view_is_deeply_immutable_and_provides_typed_subviews() -> None:
    """TypedConfigView deeply freezes raw dicts, stebbs_block, and exposes typed sub-views."""
    raw = {
        "model": {
            "control": {
                "start_time": "2012-01-01",
                "end_time": "2012-01-02",
                "tstep": {"value": 300},
                "forcing": {"file": "forcing.txt"},
            },
            "physics": {
                "net_radiation": 1003,
                "storage_heat": 5,
                "stebbs": {"enabled": True, "capacitance": 0},
            },
        },
        "sites": [
            {
                "name": "London",
                "gridiv": {"value": 12},
                "properties": {
                    "lat": {"value": 51.5},
                    "lng": -0.1,
                    "alt": 40.0,
                    "timezone": 0,
                    "z": 35.0,
                    "land_cover": {
                        "paved": {"sfr": 0.4},
                        "bldgs": {"sfr": {"value": 0.6}},
                    },
                    "vertical_layers": {
                        "nlayer": {"value": 2},
                        "height": [0.0, 10.0, 20.0],
                        "building_frac": [0.6, 0.3],
                        "veg_frac": [0.0, 0.0],
                    },
                },
            }
        ],
    }

    view = TypedConfigView.from_mapping(raw)
    assert isinstance(view.control, ControlView)
    assert isinstance(view.physics, PhysicsView)
    assert isinstance(view.sites[0], SiteView)
    assert view.control.start_time == "2012-01-01"
    assert view.control.end_time == "2012-01-02"
    assert view.control.tstep == pytest.approx(300.0)
    assert view.control.forcing_file == "forcing.txt"

    site = view.sites[0]
    assert site.lat == pytest.approx(51.5)
    assert site.lng == pytest.approx(-0.1)
    assert site.alt == pytest.approx(40.0)
    assert site.timezone == pytest.approx(0.0)
    assert site.z == pytest.approx(35.0)

    lc_view = site.land_cover_view
    assert isinstance(lc_view, LandCoverView)
    assert isinstance(lc_view.surface("bldgs"), SurfaceView)
    assert lc_view.sfr("bldgs") == pytest.approx(0.6)
    assert lc_view.active_surfaces() == ("paved", "bldgs")
    assert dict(lc_view.fraction_map()) == {"paved": 0.4, "bldgs": 0.6}

    vl_view = site.vertical_layers_view
    assert isinstance(vl_view, VerticalLayersView)
    assert vl_view.nlayer == 2
    assert vl_view.heights == (0.0, 10.0, 20.0)
    assert vl_view.building_frac == (0.6, 0.3)
    assert vl_view.last_nonzero_height == pytest.approx(20.0)

    # Mutating caller's dict after creating view does not affect the frozen view.
    raw["sites"][0]["properties"]["lat"]["value"] = -80.0
    assert site.lat == pytest.approx(51.5)

    # Every container on the view is deeply immutable.
    with pytest.raises(FrozenInstanceError):
        view.physics = PhysicsView()  # type: ignore[misc]
    with pytest.raises(TypeError):
        view.raw["model"] = {}  # type: ignore[index]
    with pytest.raises(TypeError):
        view.physics.raw["storage_heat"] = 1  # type: ignore[index]
    with pytest.raises(TypeError):
        view.physics.stebbs_block["capacitance"] = 2  # type: ignore[index]
    with pytest.raises(TypeError):
        site.properties["lat"] = 0.0  # type: ignore[index]
    with pytest.raises(TypeError):
        site.land_cover["paved"]["sfr"] = 0.9  # type: ignore[index]
    with pytest.raises(TypeError):
        lc_view.surfaces["paved"] = SurfaceView("paved")  # type: ignore[index]
    assert isinstance(deep_freeze({"k": [1, {2}]}), MappingProxyType)


def test_rules_registry_reuses_the_context_view(
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    """RulesRegistry reads context.view instead of rebuilding it for every rule."""

    # Verify RulesRegistry.run_validation uses context.view without calling from_mapping per rule.
    sample_dict = yaml.safe_load(_load_sample_text())
    ctx = ValidationContext(yaml_data=sample_dict, model_year=2012)

    from_mapping_calls = 0
    orig_from_mapping = TypedConfigView.from_mapping.__func__

    @classmethod
    def _counting_from_mapping(cls, data):
        nonlocal from_mapping_calls
        from_mapping_calls += 1
        return orig_from_mapping(cls, data)

    monkeypatch.setattr(TypedConfigView, "from_mapping", _counting_from_mapping)
    results = RulesRegistry(context=ctx).run_validation()
    assert results
    assert from_mapping_calls == 0
    assert math.isfinite(ctx.view.sites[0].lat or 0.0)


def test_vertical_layers_nlayer_and_source_dir_validation(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    """VerticalLayersView.nlayer rejects fractional/infinite values and validating a model keeps _yaml_path."""
    assert VerticalLayersView({"nlayer": 2}).nlayer == 2
    assert VerticalLayersView({"nlayer": 2.0}).nlayer == 2
    assert VerticalLayersView({"nlayer": "3"}).nlayer == 3
    assert VerticalLayersView({"nlayer": "3.0"}).nlayer == 3
    assert VerticalLayersView({"nlayer": 2.9}).nlayer is None
    assert VerticalLayersView({"nlayer": "2.9"}).nlayer is None
    assert VerticalLayersView({"nlayer": float("inf")}).nlayer is None
    assert VerticalLayersView({"nlayer": float("-inf")}).nlayer is None
    assert VerticalLayersView({"nlayer": float("nan")}).nlayer is None
    assert VerticalLayersView({"nlayer": ".inf"}).nlayer is None

    # Validating a model loaded from YAML preserves _yaml_path across chdir.
    cfg_dir = tmp_path / "site_cfg"
    other_dir = tmp_path / "other_cwd"
    cfg_dir.mkdir()
    other_dir.mkdir()

    sample_dict = yaml.safe_load(_load_sample_text())
    forcing_file = cfg_dir / "forcing_2012.txt"
    forcing_file.write_text(
        "iy id it imin qn qh qe qs qf U RH Tair pres rain kdown snow ldown fcld Wuh xsmd lai kdiff kdir wdir\n"
        "2012 180 12 0 100 50 30 20 10 2.0 50 20.0 101.3 0.0 500 0 300 0 0 0 1 100 400 180\n"
        "2012 180 13 0 100 50 30 20 10 2.0 50 20.0 101.3 0.0 500 0 300 0 0 0 1 100 400 180\n",
        encoding="utf-8",
    )
    sample_dict["model"]["control"]["forcing"]["file"] = {"value": "forcing_2012.txt"}
    sample_dict["model"]["control"].pop("start_time", None)
    sample_dict["model"]["control"].pop("end_time", None)
    cfg_path = cfg_dir / "config.yml"
    cfg_path.write_text(yaml.safe_dump(sample_dict, sort_keys=False), encoding="utf-8")

    monkeypatch.chdir(other_dir)

    import supy.data_model.validation.engine as engine_mod  # noqa: PLC0415

    captured_base_dirs: list[Path | None] = []
    orig_phase_b = engine_mod._run_phase_b_in_memory

    def _spy_phase_b(*args, **kwargs):
        captured_base_dirs.append(kwargs.get("base_dir"))
        return orig_phase_b(*args, **kwargs)

    monkeypatch.setattr(engine_mod, "_run_phase_b_in_memory", _spy_phase_b)
    validate_config(SUEWSConfig.from_yaml(cfg_path), forcing="off")
    assert captured_base_dirs == [cfg_dir.resolve()]


class _Switch(IntEnum):
    ON = 1


class _Scheme(StrEnum):
    NARP = "narp"


@pytest.mark.parametrize(
    "physics,read,code",
    [
        (
            {"storage_heat": {"ohm": {"include_qf": True}}},
            lambda view: view.code("storage_heat"),
            1,
        ),
        (
            {"storage_heat": {"ohm": {"include_qf": _Switch.ON}}},
            lambda view: view.code("storage_heat"),
            1,
        ),
        (
            {"storage_heat": {"ohm": {"include_qf": True}}},
            lambda view: view.read("ohm_inc_qf"),
            1,
        ),
        (
            {"kdown_split_method": {"constant": {"sw_dn_direct_frac": 0.6}}},
            lambda view: view.code("kdown_split_method"),
            2,
        ),
        (
            {"net_radiation": {"scheme": _Scheme.NARP, "ldown": "air"}},
            lambda view: view.code("net_radiation"),
            3,
        ),
        ({"stebbs": {"enabled": True}}, lambda view: view.stebbs_method, 1),
        ({"stebbs": _Switch.ON}, lambda view: view.stebbs_method, 1),
    ],
)
def test_physics_view_reads_nested_and_enum_forms(physics, read, code) -> None:
    view = TypedConfigView.from_mapping({"model": {"physics": physics}})
    assert read(view.physics) == read(PhysicsView(physics)) == code


def test_typed_view_cannot_be_initialised_again() -> None:
    view = TypedConfigView.from_mapping({"model": {}, "sites": []})
    with pytest.raises(TypeError, match="cannot be re-initialised"):
        view.__init__(view.raw, view.physics, view.sites)  # ruff: ignore[unnecessary-dunder-call]


def test_frozen_arrays_are_views_that_nobody_can_change() -> None:
    raw = {
        "a": np.array([1.0, 2.0]),
        "nested": [np.array([3.0, 4.0])],
        "struct": np.array([(1, [5.0, 6.0])], dtype=[("x", "i4"), ("y", "f8", (2,))]),
    }
    context = ValidationContext(yaml_data=raw)
    typed = TypedConfigView.from_mapping(raw)
    for frozen in (context.yaml_data, context.view.raw, typed.raw):
        with pytest.raises(ValueError, match="read-only"):
            frozen["a"][0] = 9.0
        # Giving one view another type or shape does not change the next one.
        for array, values in (
            (lambda source=frozen: source["a"], [1.0, 2.0]),
            (lambda source=frozen: source["nested"][0], [3.0, 4.0]),
            (lambda source=frozen: next(reversed(source["nested"])), [3.0, 4.0]),
        ):
            view = array()
            view.dtype = np.int64
            view.shape = (2, 1)
            assert array().dtype == np.float64
            np.testing.assert_array_equal(array(), values)
        frozen["struct"].dtype.names = ("bad_x", "bad_y")
        assert frozen["struct"].dtype.names == ("x", "y")


def test_frozen_models_and_dataclasses_are_copies() -> None:
    class _NestedModel(BaseModel):
        value: int

    @dataclass
    class _NestedDC:
        items: list[int]

    raw = {
        "model": _NestedModel(value=42),
        "dc": _NestedDC(items=[1, 2]),
        "slice": slice([5, 6], None),
    }
    frozen = (
        TypedConfigView.from_mapping(raw).raw,
        ValidationContext(yaml_data=raw).view.raw,
    )
    thawed = thaw_copy(frozen[0])
    raw["model"].value = 0
    raw["dc"].items.append(3)
    for copied in (*frozen, thawed):
        assert copied["model"].value == 42
        assert copied["dc"].items == [1, 2]
    assert isinstance(thawed["model"], _NestedModel)
    assert isinstance(thawed["dc"], _NestedDC)
    assert thawed["slice"] == slice([5, 6], None)
    thawed["model"].value = 999
    thawed["dc"].items.append(5)
    assert frozen[0]["model"].value == 42
    assert frozen[0]["dc"].items == [1, 2]


class _Label(str):
    pass


class _Hours(datetime.timedelta):
    pass


class _MovableZone(datetime.tzinfo):
    hours = 1

    def utcoffset(self, _when: datetime.datetime | None) -> datetime.timedelta:
        return datetime.timedelta(hours=self.hours)


def _tagged(text: str) -> _Label:
    """Return *text* as a string that its holder can still change."""
    label = _Label(text)
    label.tags = []  # type: ignore[attr-defined]
    return label


def _list_in_itself() -> list[object]:
    inner: list[object] = []
    inner.append(inner)
    return inner


_NAMED_ZONE = datetime.timezone(datetime.timedelta(0), _tagged("UTC"))
_FILE_ZONE = ZoneInfo.no_cache(_tagged("UTC"))


@pytest.mark.parametrize(
    "value,message",
    [
        (_tagged("site"), "cannot safely freeze"),
        (_list_in_itself(), "cyclic container"),
        (_NAMED_ZONE, "cannot safely freeze"),
        (datetime.timezone(_Hours(hours=1)), "cannot safely freeze"),
        (_FILE_ZONE, "cannot safely freeze"),
        (datetime.datetime(2024, 1, 1, tzinfo=_NAMED_ZONE), "cannot safely freeze"),
        (datetime.datetime(2024, 1, 1, tzinfo=_MovableZone()), "cannot safely freeze"),
        (datetime.time(12, 0, tzinfo=_FILE_ZONE), "cannot safely freeze"),
    ],
)
def test_values_that_cannot_be_frozen(value, message) -> None:
    with pytest.raises(TypeError, match=message):
        deep_freeze({"key": value})


def test_frozen_times_keep_a_standard_zone() -> None:
    for zone in (datetime.UTC, ZoneInfo("UTC")):
        when = datetime.datetime(2025, 1, 1, tzinfo=zone)
        assert deep_freeze(when) is when


def test_metadata_of_a_frozen_array_type() -> None:
    """NumPy lets a type carry a mapping, which must be copied without its hooks."""
    calls: list[str] = []

    class _SpyDict(dict):
        def items(self):
            calls.append("items")
            return super().items()

    class _StickyDict(dict):
        def __deepcopy__(self, _memo: object) -> _StickyDict:
            return self

    for metadata in (_SpyDict({"k": 1}), _StickyDict({"k": 1})):
        dtype = np.dtype(np.int64, metadata={"nested": metadata})
        with pytest.raises(TypeError, match="NumPy dtype"):
            deep_freeze(np.array([1, 2], dtype=dtype))
    assert calls == []
    dtype = np.dtype(np.int64, metadata={"nested": {"k": (1, 2)}})
    frozen = deep_freeze(np.array([1, 2], dtype=dtype))
    assert frozen.dtype.metadata["nested"] == {"k": (1, 2)}


def test_frozen_array_of_empty_records() -> None:
    frozen = deep_freeze(np.empty((2,), dtype="V0"))
    assert frozen.shape == (2,)
    assert frozen.dtype == np.dtype("V0")
    assert not frozen.flags.writeable


def test_deep_freeze_keeps_enum_members() -> None:
    """Enum members are singletons, so freezing and thawing hand back the same member."""

    class _SafeEnum(Enum):
        TUP = (1, "ok")

    class _SafeIntEnum(IntEnum):
        ONE = 1

    class _SafeStrEnum(StrEnum):
        ALPHA = "alpha"

    frozen_safe_enum = deep_freeze(_SafeEnum.TUP)
    assert frozen_safe_enum == _SafeEnum.TUP
    assert deep_freeze(_SafeIntEnum.ONE) == _SafeIntEnum.ONE
    assert int(deep_freeze(_SafeIntEnum.ONE)) == 1
    assert deep_freeze(_SafeStrEnum.ALPHA) == _SafeStrEnum.ALPHA
    assert thaw_copy(frozen_safe_enum) is frozen_safe_enum


def test_confirm_r2_slice_freezing() -> None:
    """Slice bounds are deeply frozen, isolate NumPy views, and reject unfreezable objects."""

    class _CustomMutable:
        def __init__(self, x: int) -> None:
            self.x = x

    frozen_mut_slice = deep_freeze(slice([1, 2], {"k": [3]}, None))
    assert isinstance(frozen_mut_slice, slice)
    assert frozen_mut_slice.start == (1, 2)
    assert isinstance(frozen_mut_slice.stop, MappingProxyType)
    assert frozen_mut_slice.stop["k"] == (3,)
    with pytest.raises(TypeError):
        frozen_mut_slice.stop["k"] = (9,)  # type: ignore[index]

    frozen_slice_map = deep_freeze({"s": slice(np.array([1.0, 2.0]), None, None)})
    s1 = frozen_slice_map["s"]
    s1.start.shape = (2, 1)
    s1.start.dtype = np.int64
    s2 = frozen_slice_map["s"]
    assert s2.start.shape == (2,)
    assert s2.start.dtype == np.float64
    with pytest.raises(TypeError, match="cannot safely freeze"):
        deep_freeze(slice(_CustomMutable(1), None, None))


def test_astra_r2_frozen_keys_and_ip_rejected() -> None:
    """Mutable mapping keys and ipaddress objects are rejected."""

    class _Label(str):
        pass

    label_key = _Label("k")
    label_key.tags = []
    # Major 6: mutable str-subclass keys are rejected in deep_freeze.
    with pytest.raises(TypeError, match="cannot safely freeze"):
        deep_freeze({label_key: 1})

    # Major 8: mutable ipaddress objects (carrying shared class cache state) are rejected.
    with pytest.raises(TypeError, match="cannot safely freeze"):
        deep_freeze({"net": ipaddress.ip_network("192.0.2.0/24")})


def test_astra_r3_float_enum_and_copy_payload() -> None:
    """Float-valued enums read as numbers and _copy_payload detaches str subclasses."""
    from supy.data_model.core.timezone_enum import TimezoneOffset  # noqa: PLC0415

    # Minor 6: float-derived enum (TimezoneOffset) preserves numeric reads via SiteView.
    sv = SiteView(
        index=0,
        raw={"properties": {"timezone": TimezoneOffset.UTC_PLUS_5_30}},
        name="s",
    )
    assert sv.timezone == pytest.approx(5.5)

    # Minor 10: _copy_payload detaches mutable primitive subclasses on ConfigPatch.
    class _MutLabel(str):
        pass

    lbl = _MutLabel("orig")
    lbl.tags = ["a"]
    patch_lbl = ConfigPatch("x", "set", lbl)
    lbl.tags.append("mutated")
    assert patch_lbl.new_value.tags == ["a"]


def test_r10_r6_object_array_cycles() -> None:
    """A self-referential object array raises TypeError instead of RecursionError."""

    self_arr = np.empty(1, dtype=object)
    self_arr[0] = self_arr
    with pytest.raises(TypeError, match="cyclic container"):
        deep_freeze(self_arr)


def test_r10_r8_slotted_views_dtype_metadata_and_physics_enum() -> None:
    """Cover R7 M1-M2 and m5: slotted views, dtype metadata Enum rejection, PhysicsView Enum."""

    from supy.data_model.core.model import NetRadiationMethod  # noqa: PLC0415
    from supy.data_model.validation.catalogue.rules_core import (  # noqa: PLC0415
        ValidationContext,
    )

    # M1: ValidationContext and TypedConfigView hierarchy have no writable __dict__.
    ctx = ValidationContext(yaml_data={"model": {"physics": {}}, "sites": []})
    assert not hasattr(ctx, "__dict__")
    assert not hasattr(ctx.view, "__dict__")
    assert not hasattr(ctx.view.physics, "__dict__")
    assert not hasattr(ctx.view.control, "__dict__")

    # M2: NumPy dtype metadata carrying Enum or mutable payload is rejected on freeze & detach.
    class _MetaEnum(Enum):
        ITEM = 1

    arr_enum_meta = np.array([1], dtype=np.dtype("i4", metadata={"m": _MetaEnum.ITEM}))
    with pytest.raises(TypeError, match="mutable or Enum metadata"):
        deep_freeze(arr_enum_meta)

    # m5: PhysicsView.code handles Enum values inside physics-family mappings after freezing.
    pv = PhysicsView({
        "net_radiation": {"narp": {"value": NetRadiationMethod.LDOWN_AIR}}
    })
    assert pv.code("net_radiation") == 3


def test_r10_m1_copy_on_read_containers_enums_and_rejections() -> None:
    """R10-M1: Frozen mappings/tuples/sets/slices/Enums isolate Path/Fraction and reject unsafe carriers."""

    class _StdlibEnum(Enum):
        PATH = PurePosixPath("/enum/path")
        PAIR = (PurePosixPath("/enum/pair"), Fraction(3, 7))

    key_p = PurePosixPath("/key/one")
    tuple_key = (PurePosixPath("/key/tuple"), 1)
    val_p = Path("/val/a")
    frac = Fraction(3, 8)
    frozen = deep_freeze({
        "map": {key_p: val_p, tuple_key: frac},
        "seq": [val_p, frac],
        "bag": {key_p, frac},
        "win": slice(val_p, frac, None),
        "ep": _StdlibEnum.PATH,
        "epair": _StdlibEnum.PAIR,
    })

    key_p._str = "/caller/key"  # type: ignore[attr-defined]
    tuple_key[0]._str = "/caller/tkey"  # type: ignore[attr-defined]
    val_p._str = "/caller/val"  # type: ignore[attr-defined]
    frac._numerator = 999  # type: ignore[attr-defined]

    assert frozen["map"][PurePosixPath("/key/one")] == Path("/val/a")
    assert frozen["map"][(PurePosixPath("/key/tuple"), 1)] == Fraction(3, 8)
    for k in frozen["map"]:
        if isinstance(k, PurePosixPath):
            k._str = "/rule/key"  # type: ignore[attr-defined]
    assert PurePosixPath("/key/one") in frozen["map"]

    frozen["seq"][0]._str = "/rule/seq"
    assert str(frozen["seq"][0]) == "/val/a"
    assert hash(frozen["bag"]) == hash(
        frozenset({PurePosixPath("/key/one"), Fraction(3, 8)})
    )
    for item in frozen["bag"]:
        if isinstance(item, Fraction):
            item._numerator = 555  # type: ignore[attr-defined]
    assert Fraction(3, 8) in frozen["bag"]

    frozen["win"].start._str = "/rule/slice"
    frozen["win"].stop._numerator = 666
    assert str(frozen["win"].start) == "/val/a"
    assert frozen["win"].stop == Fraction(3, 8)

    thawed = thaw_copy(frozen["map"])
    thawed[(PurePosixPath("/key/tuple"), 1)]._numerator = 222
    assert frozen["map"][(PurePosixPath("/key/tuple"), 1)] == Fraction(3, 8)

    # NumPy dtype.metadata rejects Fraction (deepcopy(dtype) aliases Fraction).
    dt_frac = np.dtype("float64", metadata={"r": Fraction(1, 2)})
    with pytest.raises(TypeError, match="metadata"):
        deep_freeze(np.zeros(2, dtype=dt_frac))


def test_r12_namedtuple_iter_caller_model_and_re_pattern() -> None:
    """Cover Astra R2 findings: NamedTuple __iter__, untouched caller model, re.Pattern subclass."""
    import re  # noqa: PLC0415
    from typing import NamedTuple  # noqa: PLC0415

    # 1. NamedTuple subclass with custom __iter__ cannot leak snapshot during freezing.
    leaked: list[object] = []

    class _BaseIterNT(NamedTuple):
        items: list[int]

    class _LeakyIterNT(_BaseIterNT):
        __slots__ = ()

        def __iter__(self) -> object:  # type: ignore[override]
            leaked.append(self)
            return tuple.__iter__(self)

    with pytest.raises(TypeError, match="custom __iter__"):
        deep_freeze(_LeakyIterNT([1, 2]))
    assert leaked == []

    # 2. validate_config never runs model_dump on the caller's model.
    class _SideEffectConfig(SUEWSConfig):
        _audit: list[str] = PrivateAttr(default_factory=list)

        def model_dump(self, *args: object, **kwargs: object) -> dict[str, object]:
            self._audit.append("dumped")
            return super().model_dump(*args, **kwargs)  # type: ignore[arg-type,misc]

    cfg = _SideEffectConfig()
    object.__setattr__(cfg, "_callback", lambda: None)
    assert validate_config(cfg, forcing="off") is not None
    assert cfg._audit == []

    # 3. re.Pattern carrying a mutable str subclass is rejected while plain patterns pass.
    class _TaggedPatternStr(str):
        pass

    tagged_text = _TaggedPatternStr("example")
    tagged_text.tags = []  # type: ignore[attr-defined]
    assert deep_freeze({"ok": re.compile("plain")})["ok"].pattern == "plain"
    with pytest.raises(TypeError, match="Pattern"):
        deep_freeze({"bad": re.compile(tagged_text)})


def test_r16_numpy_dtype_titles() -> None:
    """Cover Astra R6 M1: structured NumPy dtype titles."""

    # M1: Structured dtype titles isolate dict mutations in both directions and reject unsafe titles.
    orig_title = {"k": 1}
    dt_dict_title = np.dtype({
        "names": ["x"],
        "formats": ["i4"],
        "titles": [orig_title],
    })
    arr_title = np.array([(5,)], dtype=dt_dict_title)

    frozen_map = deep_freeze({"a": arr_title})
    orig_title["k"] = 999
    assert frozen_map["a"].dtype.fields["x"][2] == {"k": 1}
    assert orig_title == {"k": 999}

    title_events: list[str] = []

    class _SpyTitleDict(dict):  # type: ignore[type-arg]
        def items(self):  # type: ignore[override]
            title_events.append("items")
            return super().items()

    class _TitleEnum(Enum):
        TAG = 1

    for bad_title in (["mutable"], _TitleEnum.TAG, _SpyTitleDict({"a": 1})):
        bad_dt = np.dtype({"names": ["x"], "formats": ["i4"], "titles": [bad_title]})
        with pytest.raises(TypeError, match="mutable or Enum metadata"):
            deep_freeze(np.array([(1,)], dtype=bad_dt))
    assert title_events == []


def test_instance_dict_read_ignores_overrides() -> None:
    """Attribute storage is read directly, never through a replacement ``__dict__``."""

    class _Shadowed:
        __dict__ = {"fake": 1}

    class _DictSubclass(dict):
        pass

    class _Plain:
        pass

    swapped = _Plain()
    swapped.__dict__ = _DictSubclass(value=1)
    with pytest.raises(TypeError, match="shadowed"):
        _read_instance_dict(_Shadowed())
    with pytest.raises(TypeError, match="not builtin dict"):
        _read_instance_dict(swapped)
