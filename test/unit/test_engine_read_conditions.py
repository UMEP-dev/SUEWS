"""The validation engine and pre-check decide field activation from the schema (gh#2687).

Two guarantees live here:

1. **Source guard.** Neither ``validation/engine.py`` nor
   ``validation/pipeline/phase_a.py`` defines, imports or reads a hand-written
   activation predicate of its own; both consult ``compile_activation_graph``
   from ``validation/read_conditions.py``, and the transitional parity test
   files and spies from gh#2662 and gh#2672 are gone.
2. **Behavioural contracts through ``validate_config``.** Live-model shape
   checks now follow the model-source ``read_when`` declarations, each paired
   with a positive control in the opposite direction:
   - ``model.physics.stebbs.parameters`` (declared ``never``) is skipped by the
     engine's live-model shape check when mutated to ``None``, whereas
     ``capacitance`` with STEBBS enabled is still rejected;
   - ``sites[0].initial_states.roofs`` is skipped when nulled under lumped EHC
     without SPARTACUS, whereas under SPARTACUS radiation it is rejected;
   - ``sites[0].properties.land_cover.paved.thermal_layers`` is skipped when
     nulled under DyOHM-building (``storage_heat = 8``), whereas
     ``bldgs.thermal_layers`` in the same setting is rejected;
   - an unreadable mutated switch (``snow_use = "bad"``) fails closed and keeps
     checking its dependent block (``sites[0].properties.snow``), whereas
     ``snow_use = 0`` skips a nulled ``snow`` block.
"""

from __future__ import annotations

import ast
import copy
from pathlib import Path
import re

import pytest
import yaml

from supy.data_model.core.config import SUEWSConfig
from supy.data_model.core.physics_families import flatten_physics_in_config
from supy.data_model.validation.engine import validate_config

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID"),
]

_REPO_ROOT = Path(__file__).resolve().parents[2]
_ENGINE_PATH = _REPO_ROOT / "src/supy/data_model/validation/engine.py"
_PRECHECK_PATH = _REPO_ROOT / "src/supy/data_model/validation/pipeline/structure_checks.py"
_READ_CONDITIONS_TEST_PATH = _REPO_ROOT / "test/unit/test_read_conditions.py"
_SAMPLE_PATH = _REPO_ROOT / "src/supy/sample_data/sample_config.yml"
_STEBBS_SAMPLE_PATH = (
    _REPO_ROOT / "test/fixtures/data_test/stebbs_test/sample_config.yml"
)

_FORBIDDEN_DEFS = frozenset({
    "_is_live_model_field_inactive",
    "_is_live_model_entirely_inactive",
    "_is_phase_a_field_inactive",
    "_resolve_phase_a_physics_context",
    "_surface_thermal_layer_contract",
})
_FORBIDDEN_IMPORT_RE = re.compile(
    r"^(?:is_.+_active(?:_for_.+)?|resolve_.+_code|resolve_stebbs_shared_temp_fields)$"
)
_FORBIDDEN_ATTR_RE = re.compile(
    r"^(?:_is_.+_active|_SCHEME_GATED_.+|_GATED_SITE_.+|_active_shared_temp_fields)$"
)


def _load_flat(path: Path) -> dict:
    mapping = yaml.safe_load(path.read_text(encoding="utf-8"))
    flatten_physics_in_config(mapping)
    return mapping


def _getattr_literal_name(node: ast.Call) -> str | None:
    """Return the string attribute name from ``getattr(obj, 'name', ...)``, else None."""
    if not (isinstance(node.func, ast.Name) and node.func.id == "getattr"):
        return None
    if len(node.args) < 2 or not isinstance(node.args[1], ast.Constant):
        return None
    return node.args[1].value if isinstance(node.args[1].value, str) else None


def _set(node: dict, key: str, value) -> None:
    if isinstance(node.get(key), dict) and "value" in node[key]:
        node[key]["value"] = value
    else:
        node[key] = value


def test_engine_and_precheck_carry_no_activation_predicate_of_their_own() -> None:
    """AST guard: engine.py and phase_a.py consult only compile_activation_graph."""
    for source_path in (_ENGINE_PATH, _PRECHECK_PATH):
        tree = ast.parse(
            source_path.read_text(encoding="utf-8"), filename=str(source_path)
        )
        found_defs: list[str] = []
        found_imports: list[str] = []
        found_attrs: list[str] = []
        calls_compiled_graph = False

        for node in ast.walk(tree):
            if isinstance(node, (ast.FunctionDef, ast.AsyncFunctionDef)):
                if node.name in _FORBIDDEN_DEFS:
                    found_defs.append(node.name)
            elif isinstance(node, ast.ImportFrom):
                for alias in node.names:
                    if _FORBIDDEN_IMPORT_RE.match(alias.name):
                        found_imports.append(alias.name)
                    if alias.name == "compile_activation_graph":
                        calls_compiled_graph = True
            elif isinstance(node, ast.Attribute):
                if _FORBIDDEN_ATTR_RE.match(node.attr):
                    found_attrs.append(node.attr)
            elif isinstance(node, ast.Call):
                attr_name = _getattr_literal_name(node)
                if attr_name is not None and _FORBIDDEN_ATTR_RE.match(attr_name):
                    found_attrs.append(attr_name)

        rel = source_path.relative_to(_REPO_ROOT)
        assert not found_defs, (
            f"{rel} defines forbidden activation helpers: {found_defs}"
        )
        assert not found_imports, (
            f"{rel} imports hand-written activation predicates: {found_imports}"
        )
        assert not found_attrs, (
            f"{rel} accesses private model activation attributes: {found_attrs}"
        )
        assert calls_compiled_graph, (
            f"{rel} must consult compile_activation_graph from read_conditions"
        )

    assert not (_REPO_ROOT / "test/unit/test_activation_parity.py").exists()
    assert not (_REPO_ROOT / "test/unit/known_activation_parity_gaps.json").exists()

    rc_test_text = _READ_CONDITIONS_TEST_PATH.read_text(encoding="utf-8")
    assert "class _Recorder" not in rc_test_text
    assert "_is_live_model_field_inactive" not in rc_test_text
    assert "_is_live_model_entirely_inactive" not in rc_test_text


def test_never_read_stebbs_same_switch_skipped_while_active_switch_checked() -> None:
    """``stebbs.same_albedo_wall`` (read_when: never) skips the shape check; active ``capacitance`` does not."""
    cfg_param = SUEWSConfig(**_load_flat(_SAMPLE_PATH))
    object.__setattr__(  # ruff: ignore[unnecessary-dunder-call]
        cfg_param.model.physics.stebbs, "same_albedo_wall", None
    )
    rep_param = validate_config(
        cfg_param, mode="dev", forcing="off", science_fixes="off"
    )
    shape_errors = [
        i.message for i in rep_param.errors if i.code == "invalid_model_state"
    ]
    assert not shape_errors, shape_errors

    # Positive control: with STEBBS enabled, capacitance is read and null triggers INVALID_MODEL_STATE.
    cfg_cap = SUEWSConfig(**_load_flat(_STEBBS_SAMPLE_PATH))
    object.__setattr__(  # ruff: ignore[unnecessary-dunder-call]
        cfg_cap.model.physics.stebbs, "capacitance", None
    )
    rep_cap = validate_config(cfg_cap, mode="dev", forcing="off", science_fixes="off")
    assert not rep_cap.is_valid
    assert any(
        i.code == "invalid_model_state"
        and "INVALID_MODEL_STATE" in i.raw_code
        and "model.physics.stebbs.capacitance: value cannot be null" in i.message
        for i in rep_cap.errors
    ), [(i.code, i.raw_code, i.message) for i in rep_cap.errors]


def test_facet_initial_states_skipped_without_spartacus_and_checked_with_spartacus() -> None:
    """``initial_states.roofs`` is read only with SPARTACUS radiation, not lumped EHC alone."""
    ehc_only = _load_flat(_SAMPLE_PATH)
    _set(ehc_only["model"]["physics"], "storage_heat", 5)
    _set(ehc_only["model"]["physics"], "ehc_surface_coupling", 1)
    _set(ehc_only["model"]["physics"], "net_radiation", 3)
    cfg_ehc = SUEWSConfig(**ehc_only)
    object.__setattr__(  # ruff: ignore[unnecessary-dunder-call]
        cfg_ehc.sites[0].initial_states, "roofs", "not-a-list"
    )
    rep_ehc = validate_config(cfg_ehc, mode="dev", forcing="off", science_fixes="off")
    ehc_shape_errors = [
        i.message for i in rep_ehc.errors if i.code == "invalid_model_state"
    ]
    assert not ehc_shape_errors, ehc_shape_errors

    # Positive control: under SPARTACUS radiation, roofs is read and malformed type triggers INVALID_MODEL_STATE.
    spartacus = _load_flat(_SAMPLE_PATH)
    _set(spartacus["model"]["physics"], "net_radiation", 1003)
    _set(spartacus["model"]["physics"], "storage_heat", 5)
    _set(spartacus["model"]["physics"], "ehc_surface_coupling", 1)
    cfg_sp = SUEWSConfig(**spartacus)
    object.__setattr__(  # ruff: ignore[unnecessary-dunder-call]
        cfg_sp.sites[0].initial_states, "roofs", "not-a-list"
    )
    rep_sp = validate_config(cfg_sp, mode="dev", forcing="off", science_fixes="off")
    assert not rep_sp.is_valid
    assert any(
        i.code == "invalid_model_state"
        and "INVALID_MODEL_STATE" in i.raw_code
        and "sites[0].initial_states.roofs: expected list, got str" in i.message
        for i in rep_sp.errors
    ), [(i.code, i.raw_code, i.message) for i in rep_sp.errors]


def test_land_cover_thermal_layers_block_skipped_on_paved_and_checked_on_bldgs_under_dyohm_building() -> (
    None
):
    """Under ``dyohm_building`` (``storage_heat = 8``), ``paved.thermal_layers`` is unread and ``bldgs`` is read."""
    base = _load_flat(_SAMPLE_PATH)
    _set(base["model"]["physics"], "storage_heat", 8)
    _set(base["sites"][0]["properties"], "lambda_c", 0.5)

    cfg_paved = SUEWSConfig(**copy.deepcopy(base))
    object.__setattr__(  # ruff: ignore[unnecessary-dunder-call]
        cfg_paved.sites[0].properties.land_cover.paved, "thermal_layers", None
    )
    rep_paved = validate_config(
        cfg_paved, mode="dev", forcing="off", science_fixes="off"
    )
    paved_shape_errors = [
        i.message for i in rep_paved.errors if i.code == "invalid_model_state"
    ]
    assert not paved_shape_errors, paved_shape_errors

    # Positive control: buildings still read thermal_layers under dyohm_building.
    cfg_bldgs = SUEWSConfig(**copy.deepcopy(base))
    object.__setattr__(  # ruff: ignore[unnecessary-dunder-call]
        cfg_bldgs.sites[0].properties.land_cover.bldgs, "thermal_layers", None
    )
    rep_bldgs = validate_config(
        cfg_bldgs, mode="dev", forcing="off", science_fixes="off"
    )
    assert not rep_bldgs.is_valid
    assert any(
        i.code == "invalid_model_state"
        and "INVALID_MODEL_STATE" in i.raw_code
        and "sites[0].properties.land_cover.bldgs.thermal_layers: value cannot be null"
        in i.message
        for i in rep_bldgs.errors
    ), [(i.code, i.raw_code, i.message) for i in rep_bldgs.errors]


def test_unreadable_live_switch_fails_closed_and_keeps_dependent_shape_check() -> None:
    """An unreadable mutated switch answers unknown (not False) and keeps checking its block."""
    base = _load_flat(_SAMPLE_PATH)
    _set(base["model"]["physics"], "snow_use", 0)

    # Disabled snow skips nulled live snow block.
    cfg_off = SUEWSConfig(**copy.deepcopy(base))
    object.__setattr__(  # ruff: ignore[unnecessary-dunder-call]
        cfg_off.sites[0].properties, "snow", None
    )
    rep_off = validate_config(cfg_off, mode="dev", forcing="off", science_fixes="off")
    assert rep_off.is_config_runnable, [i.message for i in rep_off.errors]

    # Mutating snow_use to an unreadable value fails closed and rejects snow=None.
    cfg_bad = SUEWSConfig(**copy.deepcopy(base))
    object.__setattr__(  # ruff: ignore[unnecessary-dunder-call]
        cfg_bad.model.physics, "snow_use", "bad"
    )
    object.__setattr__(  # ruff: ignore[unnecessary-dunder-call]
        cfg_bad.sites[0].properties, "snow", None
    )
    rep_bad = validate_config(cfg_bad, mode="dev", forcing="off", science_fixes="off")
    assert not rep_bad.is_valid
    assert any(
        "sites[0].properties.snow: value cannot be null" in i.message
        for i in rep_bad.errors
    ), [i.message for i in rep_bad.errors]
