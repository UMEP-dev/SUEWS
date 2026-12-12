"""Compare live Pydantic registrations with the same ledger as the AST lint."""

from importlib import import_module
from importlib.machinery import ModuleSpec
from importlib.util import module_from_spec, spec_from_file_location
import inspect
import json
from pathlib import Path
import sys

from pydantic import BaseModel, model_validator
import pytest

from supy.data_model import core

pytestmark = [pytest.mark.unit, pytest.mark.contract("C-VALID")]

ROOT = Path(__file__).resolve().parents[2]
SOURCE = ROOT / "src/supy/data_model/core"
BASELINE = ROOT / "scripts/lint/model_validator_delegation_baseline.json"


def _models(root=BaseModel):
    """Include nested and dynamically created classes, even without module globals."""
    seen = {}
    stack = [root]
    while stack:
        cls = stack.pop()
        if id(cls) not in seen:
            seen[id(cls)] = cls
            stack.extend(type.__subclasses__(cls))
            yield cls


def _check_inventory(models, modules, expected):
    assert modules, "empty core module inventory"
    registrations = []
    for cls in models:
        if cls.__module__ not in modules:
            continue
        registry = cls.__pydantic_decorators__
        for bucket in ("root_validators", "validators"):
            assert not getattr(registry, bucket, {}), f"{cls}: legacy {bucket}"
        for name in registry.model_validators:
            # Pydantic rebinds inherited decorators to each subclass. Look up
            # the attribute owner instead of trusting the decorator's cls_ref.
            # An undecorated override still runs under the inherited registration.
            owner = next((base for base in cls.__mro__ if name in vars(base)), None)
            decorators = getattr(owner, "__pydantic_decorators__", None)
            if (
                owner is not cls
                and decorators is not None
                and name in decorators.model_validators
                and owner.__module__ in modules
            ):
                continue
            registrations.append(f"{modules[cls.__module__]}:{cls.__qualname__}.{name}")
    actual = set(registrations)
    assert len(actual) == len(registrations), (
        f"duplicate registrations: {registrations}"
    )
    assert actual == expected, (
        f"uninventoried: {sorted(actual - expected)}, stale: {sorted(expected - actual)}"
    )


def _core_modules():
    modules = {}
    for path in sorted(SOURCE.glob("*.py")):
        name = (
            core.__name__ if path.stem == "__init__" else f"{core.__name__}.{path.stem}"
        )
        module = import_module(name)
        filename = inspect.getsourcefile(module)
        assert filename, f"missing source for {name}"
        assert Path(filename).read_bytes() == path.read_bytes(), (
            f"imported {path.name} differs from checkout"
        )
        modules[module.__name__] = path.name
    unexpected = sorted(
        name
        for name, module in sys.modules.copy().items()
        if name.startswith(f"{core.__name__}.")
        and name not in modules
        and module is not None
    )
    if unexpected:
        raise AssertionError(f"loaded core modules missing from checkout: {unexpected}")
    return modules


@pytest.mark.parametrize("filename", [None, "_stale.py"])
def test_unexpected_loaded_module(monkeypatch, filename):
    name = "supy.data_model.core._stale_ns"
    monkeypatch.setitem(sys.modules, name, None)
    _core_modules()
    spec = (
        ModuleSpec(name, loader=None, is_package=True)
        if filename is None
        else spec_from_file_location(name, filename)
    )
    assert spec is not None
    monkeypatch.setitem(sys.modules, name, module_from_spec(spec))
    with pytest.raises(AssertionError) as error:
        _core_modules()
    assert str(error.value) == f"loaded core modules missing from checkout: {[name]}"


def test_runtime_model_validators_match_baseline():
    modules = _core_modules()

    entries = json.loads(BASELINE.read_text(encoding="utf-8"))["entries"]
    expected = {key for key in entries if not key.startswith("engine:")}
    _check_inventory(_models(), modules, expected)


class _Example(BaseModel):
    @model_validator(mode="after")
    def __check(self):
        return self


def test_private_validator():
    expected = {"example.py:_Example._Example__check"}
    _check_inventory([_Example], {__name__: "example.py"}, expected)


def test_shared_descriptor_and_inherited_override():
    @model_validator(mode="after")
    def shared_validator(self):
        return self

    class Parent(BaseModel):
        _check = shared_validator

    class Child(Parent):
        pass

    class Override(Parent):
        def _check(self):
            return self

    modules = {__name__: "example.py"}
    with pytest.raises(AssertionError, match=r"uninventoried: .*Parent\._check"):
        _check_inventory([Parent], modules, set())

    expected = {f"example.py:{Parent.__qualname__}._check"}
    _check_inventory([Parent, Child], modules, expected)
    with pytest.raises(AssertionError, match=r"uninventoried: .*Override\._check"):
        _check_inventory([Parent, Override], modules, expected)
    with pytest.raises(AssertionError, match=r"stale: .*Parent\._check"):
        _check_inventory([], modules, expected)


def test_duplicate_runtime_identity():
    """Distinct model objects can share a module, qualname and registration."""

    def make():
        class Same(BaseModel):
            @model_validator(mode="after")
            def check(self):
                return self

        return Same

    first, second = make(), make()
    with pytest.raises(AssertionError, match="duplicate"):
        _check_inventory(
            [first, second],
            {__name__: "example.py"},
            {f"example.py:{first.__qualname__}.check"},
        )


@pytest.mark.parametrize("bucket", ["validators", "root_validators"])
def test_legacy_bucket(bucket):
    """A legacy registration has no v2 inventory key."""

    class Example(BaseModel):
        pass

    modules = {__name__: "example.py"}
    _check_inventory([Example], modules, set())
    getattr(Example.__pydantic_decorators__, bucket)["hidden"] = object()
    with pytest.raises(AssertionError) as error:
        _check_inventory([Example], modules, set())
    assert str(error.value).splitlines()[0] == f"{Example}: legacy {bucket}"


def test_installed_source_bytes(tmp_path, monkeypatch):
    site = import_module(f"{core.__name__}.site")
    path = tmp_path / "site.py"
    path.write_bytes((SOURCE / "site.py").read_bytes())
    monkeypatch.setattr(site, "__file__", str(path))
    assert _core_modules()[site.__name__] == "site.py"
    path.write_bytes(path.read_bytes() + b"\n")
    with pytest.raises(
        AssertionError, match=r"imported site\.py differs from checkout"
    ):
        _core_modules()


def test_alias_and_factory_registrations():
    """The runtime oracle sees registrations without canonical decorators."""
    mv = model_validator

    def factory():
        def check(self):
            return self

        return model_validator(mode="after")(check)

    class Example(BaseModel):
        @mv(mode="after")
        def aliased(self):
            return self

        generated = factory()

    expected = {
        f"example.py:{Example.__qualname__}.{n}" for n in ("aliased", "generated")
    }
    _check_inventory([Example], {__name__: "example.py"}, expected)
