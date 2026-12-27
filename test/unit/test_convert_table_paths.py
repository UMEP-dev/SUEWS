"""Path containment tests for ``convert_table`` and ``convert_to_yaml``.

Verifies that ``convert_table`` never writes converted tables outside ``toDir``
when ``RunControl.nml`` carries an external ``FileInputPath`` (absolute,
parent-relative ``../``, or Windows drive/UNC path), while leaving
``FileOutputPath`` untouched so downstream callers such as ``convert_to_yaml``
preserve the user's configured output destination.
"""

import json
import logging
import os
from pathlib import Path
import re
import shutil
import sys

from click.testing import CliRunner
import f90nml
import pytest
import yaml

from supy._load import load_SUEWS_dict_ModConfig
from supy.cmd.suews_cli import cli
from supy.util.converter import (
    convert_table,
    convert_to_yaml,
    detect_input_type,
    load_df_state_file,
)
from supy.util.converter.table import table as table_mod

pytestmark = [
    pytest.mark.unit,
    pytest.mark.os_compat,
    pytest.mark.contract("C-MIGRATE"),
]

_FIXTURE_ROOT = Path(__file__).resolve().parents[1] / "fixtures" / "legacy_tables"


def _build_run_dir(
    ver: str,
    src_dir: Path,
    *,
    tables_dir: Path,
    file_input_path: str,
    file_output_path: str,
) -> None:
    """Create a run directory from a vendored legacy fixture with custom paths."""
    fixture_src = _FIXTURE_ROOT / ver
    if not (fixture_src / "RunControl.nml").exists():
        pytest.skip(f"legacy table fixture {ver} not vendored under {_FIXTURE_ROOT}")

    src_dir.mkdir(parents=True, exist_ok=True)
    tables_dir.mkdir(parents=True, exist_ok=True)

    for item in fixture_src.iterdir():
        if item.is_file() and item.name != "RunControl.nml":
            shutil.copyfile(item, tables_dir / item.name)

    rc_text = (fixture_src / "RunControl.nml").read_text(encoding="utf-8")
    updated_text = rc_text.replace(
        'FileInputPath="./Input/"', f'FileInputPath="{file_input_path}"'
    ).replace('FileOutputPath="./Output/"', f'FileOutputPath="{file_output_path}"')
    assert file_input_path in updated_text
    assert file_output_path in updated_text
    (src_dir / "RunControl.nml").write_text(updated_text, encoding="utf-8")


def _snapshot_dir_bytes(root: Path) -> dict[Path, bytes]:
    """Capture exact bytes of every file under ``root``."""
    return {
        path.relative_to(root): path.read_bytes()
        for path in sorted(root.rglob("*"))
        if path.is_file()
    }


@pytest.mark.parametrize(
    ("from_ver", "to_ver", "input_folder", "output_folder"),
    [
        pytest.param("2020a", "2024a", "Input", "Output", id="chained-2020a-to-2024a"),
        pytest.param(
            "2020a", "2021a", "Input", "Output", id="single-step-2020a-to-2021a"
        ),
        pytest.param(
            "2020a", "2020a", "CustomInput", "CustomOutput", id="same-version-2020a"
        ),
    ],
)
def test_convert_table_rewrites_absolute_fileinputpath_and_preserves_fileoutputpath(
    tmp_path, from_ver, to_ver, input_folder, output_folder
):
    """Absolute FileInputPath is rewritten into toDir; FileOutputPath is untouched."""
    src_dir = tmp_path / "absrun"
    out_dir = tmp_path / "absout"
    src_input = src_dir / input_folder
    src_output = src_dir / output_folder
    abs_input = f"{src_input.resolve().as_posix()}/"
    abs_output = f"{src_output.resolve().as_posix()}/"

    _build_run_dir(
        from_ver,
        src_dir,
        tables_dir=src_input,
        file_input_path=abs_input,
        file_output_path=abs_output,
    )
    source_before = _snapshot_dir_bytes(src_dir)
    assert (Path(input_folder) / "SUEWS_SiteSelect.txt") in source_before

    convert_table(
        str(src_dir),
        str(out_dir),
        from_ver,
        to_ver,
        validate_profiles=False,
    )

    # Source tree is untouched and external FileOutputPath was not created.
    assert _snapshot_dir_bytes(src_dir) == source_before
    assert not src_output.exists()

    # Converted tables land inside toDir under the leaf name.
    converted_site_select = out_dir / input_folder / "SUEWS_SiteSelect.txt"
    assert converted_site_select.is_file()
    assert (
        converted_site_select.read_bytes()
        != source_before[Path(input_folder) / "SUEWS_SiteSelect.txt"]
    )
    assert not (out_dir / output_folder).exists()

    # Output RunControl.nml rewrites FileInputPath only and preserves FileOutputPath.
    out_rc_path = out_dir / "RunControl.nml"
    out_rc = f90nml.read(str(out_rc_path))["runcontrol"]
    assert out_rc["fileinputpath"] == f"./{input_folder}/"
    assert out_rc["fileoutputpath"] == abs_output
    assert (
        (out_dir / out_rc["fileinputpath"]).resolve().is_relative_to(out_dir.resolve())
    )
    if to_ver == "2024a":
        assert "rslmethod" in out_rc
    if from_ver == to_ver:
        # Patching preserves comments from the source RunControl.nml.
        assert "!NEW" in out_rc_path.read_text(encoding="utf-8")


@pytest.mark.parametrize(
    ("from_ver", "to_ver"),
    [
        pytest.param("2020a", "2024a", id="chained-2020a-to-2024a"),
        pytest.param("2020a", "2020a", id="same-version-2020a"),
    ],
)
def test_convert_table_rewrites_parent_relative_fileinputpath(
    tmp_path, from_ver, to_ver
):
    """Relative ../ FileInputPath resolving outside toDir must not overwrite source."""
    shared_dir = tmp_path / "shared"
    shared_input = shared_dir / "CustomInput"
    src_dir = tmp_path / "run"
    out_dir = tmp_path / "converted"

    _build_run_dir(
        from_ver,
        src_dir,
        tables_dir=shared_input,
        file_input_path="../shared/CustomInput/",
        file_output_path="./Output/",
    )
    shared_before = _snapshot_dir_bytes(shared_dir)
    src_before = _snapshot_dir_bytes(src_dir)

    convert_table(
        str(src_dir),
        str(out_dir),
        from_ver,
        to_ver,
        validate_profiles=False,
    )

    assert _snapshot_dir_bytes(shared_dir) == shared_before
    assert _snapshot_dir_bytes(src_dir) == src_before

    converted_site_select = out_dir / "CustomInput" / "SUEWS_SiteSelect.txt"
    assert converted_site_select.is_file()
    assert (
        converted_site_select.read_bytes()
        != shared_before[Path("CustomInput") / "SUEWS_SiteSelect.txt"]
    )
    assert (out_dir / "Output").is_dir()

    out_rc = f90nml.read(str(out_dir / "RunControl.nml"))["runcontrol"]
    assert out_rc["fileinputpath"] == "./CustomInput/"
    assert out_rc["fileoutputpath"] == "./Output/"


def test_convert_table_avoids_same_leaf_collision_with_in_dir_fileoutputpath(tmp_path):
    """Rewritten FileInputPath avoids colliding with an in-toDir FileOutputPath."""
    external_input = tmp_path / "external" / "Output"
    src_dir = tmp_path / "run"
    out_dir = tmp_path / "converted"

    _build_run_dir(
        "2020a",
        src_dir,
        tables_dir=external_input,
        file_input_path=f"{external_input.resolve().as_posix()}/",
        file_output_path="./Output/",
    )
    external_before = _snapshot_dir_bytes(external_input)

    convert_table(
        str(src_dir),
        str(out_dir),
        "2020a",
        "2020a",
        validate_profiles=False,
    )

    assert _snapshot_dir_bytes(external_input) == external_before
    out_rc = f90nml.read(str(out_dir / "RunControl.nml"))["runcontrol"]
    assert out_rc["fileinputpath"] == "./Input/"
    assert out_rc["fileoutputpath"] == "./Output/"
    assert (out_dir / "Input" / "SUEWS_SiteSelect.txt").is_file()
    assert (out_dir / "Output").is_dir()
    assert list((out_dir / "Output").iterdir()) == []


def test_convert_table_same_version_preserves_relative_runcontrol_unchanged(tmp_path):
    """In-toDir relative paths leave RunControl.nml byte-for-byte unchanged."""
    src_dir = tmp_path / "relrun"
    out_dir = tmp_path / "relout"
    _build_run_dir(
        "2020a",
        src_dir,
        tables_dir=src_dir / "Input",
        file_input_path="./Input/",
        file_output_path="./Output/",
    )

    convert_table(str(src_dir), str(out_dir), "2020a", "2020a", validate_profiles=False)

    assert (out_dir / "Input" / "SUEWS_SiteSelect.txt").is_file()
    assert (out_dir / "Output").is_dir()
    assert (out_dir / "RunControl.nml").read_text(encoding="utf-8") == (
        src_dir / "RunControl.nml"
    ).read_text(encoding="utf-8")


def test_convert_table_debug_dir_keeps_external_fileinputpath_inside_to_dir(tmp_path):
    """debug_dir mode also keeps external FileInputPath inside toDir."""
    src_dir = tmp_path / "debugrun"
    out_dir = tmp_path / "debugout"
    debug_dir = tmp_path / "debug_steps"
    src_input = src_dir / "Input"
    src_output = src_dir / "Output"
    abs_output = f"{src_output.resolve().as_posix()}/"

    _build_run_dir(
        "2020a",
        src_dir,
        tables_dir=src_input,
        file_input_path=f"{src_input.resolve().as_posix()}/",
        file_output_path=abs_output,
    )
    source_before = _snapshot_dir_bytes(src_dir)

    convert_table(
        str(src_dir),
        str(out_dir),
        "2020a",
        "2024a",
        debug_dir=str(debug_dir),
        validate_profiles=False,
    )

    assert _snapshot_dir_bytes(src_dir) == source_before
    assert not src_output.exists()
    assert (out_dir / "Input" / "SUEWS_SiteSelect.txt").is_file()
    out_rc = f90nml.read(str(out_dir / "RunControl.nml"))["runcontrol"]
    assert out_rc["fileinputpath"] == "./Input/"
    assert out_rc["fileoutputpath"] == abs_output
    assert any(debug_dir.glob("run_*/step_*"))


def test_convert_table_rewrites_windows_fileinputpath_on_flat_run_dir(tmp_path):
    """Windows drive FileInputPath is rewritten into toDir even on POSIX hosts."""
    src_dir = tmp_path / "winrun"
    out_dir = tmp_path / "winout"
    win_input = "C:\\data\\site\\CustomInput\\"
    win_output = "C:\\data\\site\\Output\\"

    _build_run_dir(
        "2020a",
        src_dir,
        tables_dir=src_dir,
        file_input_path=win_input,
        file_output_path=win_output,
    )

    convert_table(str(src_dir), str(out_dir), "2020a", "2021a", validate_profiles=False)

    assert (out_dir / "CustomInput" / "SUEWS_SiteSelect.txt").is_file()
    out_rc = f90nml.read(str(out_dir / "RunControl.nml"))["runcontrol"]
    assert out_rc["fileinputpath"] == "./CustomInput/"
    assert out_rc["fileoutputpath"] == win_output


@pytest.mark.parametrize(
    ("raw_input", "expected"),
    [
        ("C:\\data\\site\\CustomInput\\", "./CustomInput/"),
        ("C:/data/site/CustomInput/", "./CustomInput/"),
        ("\\\\server\\share\\SiteInput\\", "./SiteInput/"),
        ("..\\shared\\CustomInput\\", "./CustomInput/"),
        ("C:\\", "./Input/"),
        ("../shared/Input/", "./Input/"),
    ],
)
def test_rewrite_external_fileinputpath_windows_and_case_insensitive_lookup(
    tmp_path, raw_input, expected
):
    """Unit check for Windows/parent paths and case-insensitive RunControl lookup."""
    assert not table_mod._is_within_dir(raw_input, tmp_path)
    assert table_mod._is_within_dir("./Input/", tmp_path)

    rc_path = tmp_path / "runcontrol.nml"
    rc_path.write_text(
        "&RunControl\n"
        f'FileInputPath="{raw_input}"\n'
        'FileOutputPath="/keep/me/Output/"\n'
        "Tstep=300  !keep comment\n"
        "/\n",
        encoding="utf-8",
    )

    changed = table_mod._rewrite_external_fileinputpath(
        tmp_path / "RunControl.nml", tmp_path
    )
    assert changed is True

    patched = f90nml.read(str(rc_path))["runcontrol"]
    assert patched["fileinputpath"] == expected
    assert patched["fileoutputpath"] == "/keep/me/Output/"
    assert "!keep comment" in rc_path.read_text(encoding="utf-8")


@pytest.mark.parametrize(
    ("from_ver", "to_ver"),
    [
        pytest.param("2020a", "2020a", id="same-version-2020a"),
        pytest.param("2020a", "2024a", id="chained-2020a-to-2024a"),
    ],
)
def test_convert_table_does_not_overwrite_source_when_to_dir_is_parent_of_source(
    tmp_path, from_ver, to_ver
):
    """When toDir is a parent of the source, an absolute FileInputPath inside toDir is still rewritten."""
    proj_dir = tmp_path / "proj"
    src_dir = proj_dir / "run"
    src_input = proj_dir / "shared" / "Input"
    src_output = src_dir / "Output"
    abs_input = f"{src_input.resolve().as_posix()}/"
    abs_output = f"{src_output.resolve().as_posix()}/"

    _build_run_dir(
        from_ver,
        src_dir,
        tables_dir=src_input,
        file_input_path=abs_input,
        file_output_path=abs_output,
    )
    shared_before = _snapshot_dir_bytes(src_input)
    src_before = _snapshot_dir_bytes(src_dir)

    with pytest.raises(ValueError, match="not empty"):
        convert_table(
            str(src_dir),
            str(proj_dir),
            from_ver,
            to_ver,
            validate_profiles=False,
        )

    assert _snapshot_dir_bytes(src_input) == shared_before
    assert _snapshot_dir_bytes(src_dir) == src_before
    assert not src_output.exists()

    # Defence-in-depth: _plan_output_dirs still rewrites absolute FileInputPath
    # away from src_input when planning into proj_dir.
    staged_rc = tmp_path / "staged_rc.nml"
    shutil.copyfile(src_dir / "RunControl.nml", staged_rc)
    ser_nml, planned_input, _ = table_mod._plan_output_dirs(
        staged_rc, proj_dir, source_input_dir=src_input, path_from_dir=src_dir
    )
    assert ser_nml["fileinputpath"] == "./Input/"
    assert planned_input == (proj_dir / "Input").resolve()
    assert ser_nml["fileoutputpath"] == abs_output


@pytest.mark.parametrize(
    ("from_ver", "to_ver", "layout"),
    [
        pytest.param(
            "2020a", "2020a", "abs-direct-child", id="same-version-abs-direct-child"
        ),
        pytest.param(
            "2020a", "2024a", "abs-direct-child", id="chained-abs-direct-child"
        ),
        pytest.param(
            "2020a",
            "2020a",
            "parent-rel-direct-child",
            id="same-version-parent-rel-direct-child",
        ),
        pytest.param(
            "2020a",
            "2020a",
            "rel-inside-to-dir-same-source",
            id="same-version-rel-inside-to-dir-same-source",
        ),
        pytest.param(
            "2020a",
            "2024a",
            "rel-inside-to-dir-same-source",
            id="chained-rel-inside-to-dir-same-source",
        ),
    ],
)
def test_convert_table_avoids_source_collision_when_source_input_is_direct_child_of_to_dir(
    tmp_path, from_ver, to_ver, layout
):
    """Rewriting to ./<leaf>/ must not land on the source input folder under toDir."""
    proj_dir = tmp_path / "proj"
    src_dir = proj_dir / "run"
    if layout == "rel-inside-to-dir-same-source":
        out_dir = proj_dir / "shared"
        src_input = out_dir / "Input"
        file_input_path = "../shared/Input/"
    else:
        out_dir = proj_dir
        src_input = proj_dir / "Input"
        file_input_path = (
            "../Input/"
            if layout == "parent-rel-direct-child"
            else f"{src_input.resolve().as_posix()}/"
        )

    _build_run_dir(
        from_ver,
        src_dir,
        tables_dir=src_input,
        file_input_path=file_input_path,
        file_output_path="./Output/",
    )
    if layout == "rel-inside-to-dir-same-source":
        assert table_mod._is_relative_within_dir(file_input_path, out_dir)
    source_before = _snapshot_dir_bytes(src_input)

    with pytest.raises(ValueError, match="not empty"):
        convert_table(
            str(src_dir),
            str(out_dir),
            from_ver,
            to_ver,
            validate_profiles=False,
        )

    assert _snapshot_dir_bytes(src_input) == source_before

    # Defence-in-depth: _plan_output_dirs still chooses ./Input_input/ rather
    # than colliding with a direct-child source input folder.
    staged_rc = tmp_path / "staged_rc.nml"
    shutil.copyfile(src_dir / "RunControl.nml", staged_rc)
    ser_nml, planned_input, _ = table_mod._plan_output_dirs(
        staged_rc, out_dir, source_input_dir=src_input, path_from_dir=src_dir
    )
    assert ser_nml["fileinputpath"] == "./Input_input/"
    assert planned_input == (out_dir / "Input_input").resolve()


@pytest.mark.parametrize(
    ("from_ver", "to_ver", "path_mode"),
    [
        pytest.param(
            "2020a", "2020a", "abs-shared", id="same-version-abs-shared-as-to-dir"
        ),
        pytest.param(
            "2020a", "2020a", "rel-shared", id="same-version-rel-shared-as-to-dir"
        ),
        pytest.param(
            "2020a", "2021a", "abs-shared", id="single-step-abs-shared-as-to-dir"
        ),
        pytest.param("2020a", "2024a", "abs-shared", id="chained-abs-shared-as-to-dir"),
        pytest.param("2020a", "2024a", "rel-shared", id="chained-rel-shared-as-to-dir"),
        pytest.param(
            "2020a", "2020a", "rel-child", id="same-version-rel-child-as-to-dir"
        ),
    ],
)
def test_convert_table_rejects_to_dir_equal_to_source_input_dir(
    tmp_path, from_ver, to_ver, path_mode
):
    """Raise ValueError when fromDir != toDir and toDir resolves to source input dir."""
    proj_dir = tmp_path / "proj"
    src_dir = proj_dir / "run"
    if path_mode == "rel-child":
        src_input = src_dir / "Input"
        file_input_path = "./Input/"
    else:
        src_input = proj_dir / "shared"
        file_input_path = (
            "../shared/"
            if path_mode == "rel-shared"
            else f"{src_input.resolve().as_posix()}/"
        )

    _build_run_dir(
        from_ver,
        src_dir,
        tables_dir=src_input,
        file_input_path=file_input_path,
        file_output_path="./Output/",
    )
    source_before = _snapshot_dir_bytes(src_input)
    src_before = _snapshot_dir_bytes(src_dir)

    with pytest.raises(ValueError, match="source input directory"):
        convert_table(
            str(src_dir),
            str(src_input),
            from_ver,
            to_ver,
            validate_profiles=False,
        )

    assert _snapshot_dir_bytes(src_input) == source_before
    assert _snapshot_dir_bytes(src_dir) == src_before


@pytest.mark.parametrize(
    ("from_ver", "to_ver", "use_absolute"),
    [
        pytest.param("2020a", "2020a", False, id="same-version-relative-symlink"),
        pytest.param("2020a", "2024a", False, id="chained-relative-symlink"),
        pytest.param("2020a", "2020a", True, id="same-version-abs-symlink-collision"),
    ],
)
def test_convert_table_avoids_escaping_symlink_inside_to_dir(
    tmp_path, from_ver, to_ver, use_absolute
):
    """An existing symlink in toDir targeting outside toDir is never written through."""
    src_dir = tmp_path / "run"
    src_input = src_dir / "Input"
    out_dir = tmp_path / "out"
    outside_victim = tmp_path / "outside_victim"
    outside_victim.mkdir()
    sentinel = outside_victim / "sentinel.txt"
    sentinel.write_text("keep-me\n", encoding="utf-8")

    out_dir.mkdir()
    try:
        (out_dir / "Input").symlink_to(outside_victim, target_is_directory=True)
    except (NotImplementedError, OSError) as exc:
        pytest.skip(f"Symlink creation unavailable on this platform: {exc}")

    file_input_path = (
        f"{src_input.resolve().as_posix()}/" if use_absolute else "./Input/"
    )
    _build_run_dir(
        from_ver,
        src_dir,
        tables_dir=src_input,
        file_input_path=file_input_path,
        file_output_path="./Output/",
    )
    victim_before = _snapshot_dir_bytes(outside_victim)

    with pytest.raises(ValueError, match="not empty"):
        convert_table(
            str(src_dir),
            str(out_dir),
            from_ver,
            to_ver,
            validate_profiles=False,
        )

    assert _snapshot_dir_bytes(outside_victim) == victim_before

    # Defence-in-depth: _plan_output_dirs still rewrites away from an escaping
    # symlink inside out_dir rather than writing through it.
    staged_rc = tmp_path / "staged_rc.nml"
    shutil.copyfile(src_dir / "RunControl.nml", staged_rc)
    ser_nml, planned_input, _ = table_mod._plan_output_dirs(
        staged_rc, out_dir, source_input_dir=src_input, path_from_dir=src_dir
    )
    assert ser_nml["fileinputpath"] == "./Input_input/"
    assert planned_input.is_relative_to(out_dir.resolve())
    assert _snapshot_dir_bytes(outside_victim) == victim_before


@pytest.mark.parametrize("output_path", ["./Output/", "../results/site A/daily/"])
def test_convert_to_yaml_resolves_relative_output_from_original_runcontrol(
    tmp_path, output_path
):
    """A temporary table upgrade must preserve the original output destination."""
    src_dir = tmp_path / "site" / "run"
    _build_run_dir(
        "2020a",
        src_dir,
        tables_dir=src_dir / "Input",
        file_input_path="./Input/",
        file_output_path=output_path,
    )
    out_yml = tmp_path / "new" / "config.yml"
    out_yml.parent.mkdir()

    convert_to_yaml(
        str(src_dir / "RunControl.nml"),
        str(out_yml),
        from_ver="2020a",
        validate_profiles=False,
    )

    payload = yaml.safe_load(out_yml.read_text(encoding="utf-8"))
    recorded = Path(payload["model"]["control"]["output"]["dir"])
    assert not recorded.is_absolute()
    assert (out_yml.parent / recorded).resolve() == (src_dir / output_path).resolve()


@pytest.mark.parametrize("entry_point", ["cli", "direct", "staged"])
def test_current_tables_keep_output_beside_runcontrol(tmp_path, entry_point):
    """CLI staging and direct Python reads must agree on the output folder."""
    src_dir = tmp_path / "run"
    shutil.copytree(_FIXTURE_ROOT.parent / "legacy_format" / "2025a", src_dir)
    control = src_dir / "RunControl.nml"
    out_yml = src_dir / "new" / "config.yml"
    out_yml.parent.mkdir()

    if entry_point == "cli":
        result = CliRunner().invoke(
            cli, ["convert", "-i", str(control), "-o", str(out_yml)]
        )
        assert result.exit_code == 0, result.output
    else:
        from_ver = "2025a" if entry_point == "staged" else None
        convert_to_yaml(str(control), str(out_yml), from_ver=from_ver)

    payload = yaml.safe_load(out_yml.read_text(encoding="utf-8"))
    assert Path(payload["model"]["control"]["output"]["dir"]) == Path("../Output")


def test_convert_to_yaml_preserves_absolute_fileoutputpath_and_source_tables(tmp_path):
    """convert_to_yaml keeps source tables untouched and preserves FileOutputPath."""
    src_dir = tmp_path / "yamlrun"
    src_input = src_dir / "Input"
    src_output = tmp_path / "external_results" / "Output"
    out_yml = tmp_path / "out" / "config.yml"
    out_yml.parent.mkdir(parents=True, exist_ok=True)

    _build_run_dir(
        "2020a",
        src_dir,
        tables_dir=src_input,
        file_input_path=f"{src_input.resolve().as_posix()}/",
        file_output_path=f"{src_output.resolve().as_posix()}/",
    )
    source_before = _snapshot_dir_bytes(src_dir)

    convert_to_yaml(
        str(src_dir / "RunControl.nml"),
        str(out_yml),
        from_ver="2020a",
        validate_profiles=False,
    )

    assert _snapshot_dir_bytes(src_dir) == source_before
    assert not src_output.exists()
    assert out_yml.is_file()

    payload = yaml.safe_load(out_yml.read_text(encoding="utf-8"))
    recorded_output_dir = payload["model"]["control"]["output"]["dir"]
    assert (out_yml.parent / recorded_output_dir).resolve() == src_output.resolve()


@pytest.mark.parametrize(
    "use_parent_relative",
    [
        pytest.param(False, id="absolute-external-fileinputpath"),
        pytest.param(True, id="parent-relative-external-fileinputpath"),
    ],
)
def test_convert_to_yaml_finds_forcing_in_external_fileinputpath(
    tmp_path, use_parent_relative
):
    """convert_to_yaml finds forcing files kept in an external FileInputPath."""
    src_dir = tmp_path / "yamlrun"
    external_input = tmp_path / "external_data" / "CustomInput"
    out_yml = tmp_path / "out" / "config.yml"
    out_yml.parent.mkdir(parents=True, exist_ok=True)

    file_input_path = (
        "../external_data/CustomInput/"
        if use_parent_relative
        else f"{external_input.resolve().as_posix()}/"
    )
    _build_run_dir(
        "2020a",
        src_dir,
        tables_dir=external_input,
        file_input_path=file_input_path,
        file_output_path="./Output/",
    )

    rc_data = f90nml.read(str(src_dir / "RunControl.nml"))["runcontrol"]
    filecode = rc_data["filecode"]
    dummy_forcing = external_input / f"{filecode}_2005_data_60.txt"
    dummy_forcing.write_text("iy id it imin\n2005 1 0 0\n", encoding="utf-8")
    external_before = _snapshot_dir_bytes(external_input)

    convert_to_yaml(
        str(src_dir / "RunControl.nml"),
        str(out_yml),
        from_ver="2020a",
        validate_profiles=False,
    )

    assert _snapshot_dir_bytes(external_input) == external_before
    payload = yaml.safe_load(out_yml.read_text(encoding="utf-8"))
    forcing_entry = payload["model"]["control"]["forcing"]["file"]
    recorded_forcing = (
        forcing_entry["value"] if isinstance(forcing_entry, dict) else forcing_entry
    )
    assert (out_yml.parent / recorded_forcing).resolve() == dummy_forcing.resolve()


def _set_site_lat(path_siteselect: Path, lat: str) -> None:
    """Rewrite ``lat`` in the first data row of a ``SUEWS_SiteSelect.txt``."""
    lines = path_siteselect.read_text(encoding="utf-8").splitlines()
    col = lines[1].split().index("lat")
    row = lines[2].split()
    row[col] = lat
    lines[2] = " ".join(row)
    path_siteselect.write_text("\n".join(lines) + "\n", encoding="utf-8")


def _site_lat(path_siteselect: Path) -> float:
    """Return ``lat`` from the first data row of a ``SUEWS_SiteSelect.txt``."""
    lines = path_siteselect.read_text(encoding="utf-8").splitlines()
    return float(lines[2].split()[lines[1].split().index("lat")])


class _WarningRecords(logging.Handler):
    """Keep every WARNING-or-worse message the SuPy logger emits."""

    def __init__(self) -> None:
        super().__init__(logging.WARNING)
        self.messages: list[str] = []

    def emit(self, record: logging.LogRecord) -> None:
        self.messages.append(record.getMessage())

    def naming(self, path: Path) -> list[str]:
        """Return the messages that name ``path`` as the ignored file."""
        return [msg for msg in self.messages if msg.startswith(f"Ignoring {path}:")]

    def messages_naming(self, directory: Path) -> list[str]:
        """Return the messages about ignored files directly in ``directory``."""
        return [
            msg
            for msg in self.messages
            if msg.startswith("Ignoring ")
            and Path(msg.removeprefix("Ignoring ").split(": ", 1)[0]).parent
            == directory
        ]


@pytest.fixture
def supy_warnings():
    """Capture the SuPy logger's warnings (it does not propagate to root)."""
    handler = _WarningRecords()
    logger = table_mod.logger_supy
    # other tests in the same worker can leave the shared logger above WARNING
    level = logger.level
    logger.setLevel(min(level, logging.WARNING))
    logger.addHandler(handler)
    yield handler
    logger.removeHandler(handler)
    logger.setLevel(level)


def _add_stray_copies(src_dir: Path, tables_dir: Path | None = None) -> float:
    """Put differing copies of a table and a namelist beside RunControl.nml.

    ``tables_dir`` is the run's ``FileInputPath`` (``src_dir / "Input"`` by
    default). Also moves ``CBLInput.nml`` out of it so the root holds the only
    copy. Returns the ``lat`` the run reads.
    """
    tables_dir = tables_dir or src_dir / "Input"
    lat_run = _site_lat(tables_dir / "SUEWS_SiteSelect.txt")
    shutil.copyfile(
        tables_dir / "SUEWS_SiteSelect.txt", src_dir / "SUEWS_SiteSelect.txt"
    )
    _set_site_lat(src_dir / "SUEWS_SiteSelect.txt", "10.0")
    estm = (tables_dir / "ESTMinput.nml").read_text(encoding="utf-8")
    assert "THEAT_FIX  = 19." in estm
    (src_dir / "ESTMinput.nml").write_text(
        estm.replace("THEAT_FIX  = 19.", "THEAT_FIX  = 5."), encoding="utf-8"
    )
    (tables_dir / "CBLInput.nml").rename(src_dir / "CBLInput.nml")
    return lat_run


def _build_input_run_dir(src_dir: Path) -> None:
    """Build a 2020a run directory whose tables sit in ``Input/``."""
    _build_run_dir(
        "2020a",
        src_dir,
        tables_dir=src_dir / "Input",
        file_input_path="./Input/",
        file_output_path="./Output/",
    )


@pytest.mark.parametrize(
    ("from_ver", "to_ver", "stray_names"),
    [
        pytest.param(
            "2020a",
            "2024a",
            ("SUEWS_SiteSelect.txt", "ESTMinput.nml"),
            id="chained-2020a-to-2024a",
        ),
        # The same-release copy takes only namelists from the root, but still
        # reports a differing root table that shadows a FileInputPath one.
        pytest.param(
            "2020a",
            "2020a",
            ("SUEWS_SiteSelect.txt", "ESTMinput.nml"),
            id="same-version-2020a",
        ),
    ],
)
def test_convert_table_reads_tables_from_fileinputpath_over_root(
    tmp_path, supy_warnings, from_ver, to_ver, stray_names
):
    """A stray copy beside RunControl.nml does not replace the FileInputPath one.

    The run reads tables and namelists from ``FileInputPath``, so conversion
    uses those copies and warns once about each differing root copy, naming
    both files (gh#2649). A namelist only the root has is still used, without
    a warning.
    """
    src_dir = tmp_path / "run"
    out_dir = tmp_path / "out"
    _build_input_run_dir(src_dir)
    lat_run = _add_stray_copies(src_dir)

    list_warnings = convert_table(
        str(src_dir), str(out_dir), from_ver, to_ver, validate_profiles=False
    )

    assert _site_lat(out_dir / "Input" / "SUEWS_SiteSelect.txt") == lat_run
    estm_out = f90nml.read(str(out_dir / "Input" / "ESTMinput.nml"))
    assert estm_out["estminput"]["theat_fix"] == pytest.approx(19.0)
    assert (out_dir / "Input" / "CBLInput.nml").is_file()
    for name in stray_names:
        (msg,) = supy_warnings.naming(src_dir / name)
        assert str(src_dir / "Input" / name) in msg
    assert supy_warnings.naming(src_dir / "CBLInput.nml") == []
    assert sorted(list_warnings) == sorted(supy_warnings.messages_naming(src_dir))


def test_convert_table_identical_root_copy_is_not_a_warning(tmp_path, supy_warnings):
    """A root copy with the same bytes as the FileInputPath one is not reported."""
    src_dir = tmp_path / "run"
    _build_input_run_dir(src_dir)
    shutil.copyfile(
        src_dir / "Input" / "SUEWS_SiteSelect.txt", src_dir / "SUEWS_SiteSelect.txt"
    )

    convert_table(
        str(src_dir), str(tmp_path / "out"), "2020a", "2024a", validate_profiles=False
    )

    assert supy_warnings.naming(src_dir / "SUEWS_SiteSelect.txt") == []


def test_convert_table_flat_layout_reports_nothing(tmp_path, supy_warnings):
    """With ``FileInputPath`` at the root, each file is one source, not a duplicate."""
    src_dir = tmp_path / "flat"
    _build_run_dir(
        "2020a",
        src_dir,
        tables_dir=src_dir,
        file_input_path="./",
        file_output_path="./Output/",
    )
    out_dir = tmp_path / "out"

    convert_table(str(src_dir), str(out_dir), "2020a", "2024a", validate_profiles=False)

    assert supy_warnings.messages_naming(src_dir) == []
    assert _site_lat(out_dir / "SUEWS_SiteSelect.txt") == _site_lat(
        src_dir / "SUEWS_SiteSelect.txt"
    )


@pytest.mark.parametrize("name_input_control", ["RunControl.nml", "runcontrol.nml"])
def test_select_source_files_takes_runcontrol_from_root(
    tmp_path, supy_warnings, name_input_control
):
    """``RunControl.nml`` comes from the root, even when FileInputPath has one.

    FileInputPath was read from the root control file, so that one is staged;
    a differing control file inside FileInputPath, under any spelling, is never
    staged (on a case-insensitive file system it would overwrite the root one)
    and is reported.
    """
    root = tmp_path / "run"
    input_dir = root / "Input"
    input_dir.mkdir(parents=True)
    (root / "RunControl.nml").write_text("&runcontrol\n/\n", encoding="utf-8")
    (input_dir / name_input_control).write_text(
        "&runcontrol\nfilecode='x'\n/\n", encoding="utf-8"
    )
    (input_dir / "SUEWS_Veg.txt").write_text("input\n", encoding="utf-8")
    (root / "SUEWS_Water.txt").write_text("root only\n", encoding="utf-8")
    list_warnings: list[str] = []

    selected = table_mod._select_source_files(
        input_dir, root / "RunControl.nml", ("SUEWS_*.txt", "*.nml"), list_warnings
    )

    assert selected == [
        root / "RunControl.nml",
        root / "SUEWS_Water.txt",
        input_dir / "SUEWS_Veg.txt",
    ]
    (msg,) = supy_warnings.naming(input_dir / name_input_control)
    assert str(root / "RunControl.nml") in msg
    assert list_warnings == [msg]


def test_convert_table_returns_warnings_whatever_the_logger_level(tmp_path):
    """The returned warnings do not depend on the SuPy logger's level."""
    src_dir = tmp_path / "run"
    _build_input_run_dir(src_dir)
    _add_stray_copies(src_dir)
    level = table_mod.logger_supy.level
    table_mod.logger_supy.setLevel(logging.ERROR)
    try:
        list_warnings = convert_table(
            str(src_dir),
            str(tmp_path / "out"),
            "2020a",
            "2024a",
            validate_profiles=False,
        )
    finally:
        table_mod.logger_supy.setLevel(level)

    stray = src_dir / "SUEWS_SiteSelect.txt"
    assert len([w for w in list_warnings if w.startswith(f"Ignoring {stray}:")]) == 1


def test_convert_table_flat_layout_leaves_out_second_control_file(tmp_path):
    """A second control-file spelling beside RunControl.nml is reported, not staged.

    With ``FileInputPath`` at the root, the root scan must not add back a
    ``runcontrol.nml`` the input scan already left out.
    """
    src_dir = tmp_path / "flat"
    _build_run_dir(
        "2020a",
        src_dir,
        tables_dir=src_dir,
        file_input_path="./",
        file_output_path="./Output/",
    )
    path_other = src_dir / "runcontrol.nml"
    if path_other.exists():
        pytest.skip("case-insensitive file system: one control file only")
    path_other.write_text("&runcontrol\nfilecode='x'\n/\n", encoding="utf-8")
    out_dir = tmp_path / "out"

    list_warnings = convert_table(
        str(src_dir), str(out_dir), "2020a", "2024a", validate_profiles=False
    )

    assert "runcontrol.nml" not in {path.name for path in out_dir.rglob("*")}
    assert (
        len([w for w in list_warnings if w.startswith(f"Ignoring {path_other}:")]) == 1
    )


def test_report_ignored_source_rereads_a_rewritten_file(tmp_path):
    """A copy rewritten with the same size and timestamp is compared afresh."""
    path_used = tmp_path / "used.txt"
    path_other = tmp_path / "other.txt"
    path_used.write_bytes(b"lat 51.5\n")
    path_other.write_bytes(b"lat 51.5\n")
    list_warnings: list[str] = []
    table_mod._report_ignored_source(path_other, path_used, list_warnings)
    assert list_warnings == []

    stat_before = path_other.stat()
    path_other.write_bytes(b"lat 10.0\n")
    os.utime(path_other, ns=(stat_before.st_atime_ns, stat_before.st_mtime_ns))
    table_mod._report_ignored_source(path_other, path_used, list_warnings)

    assert len(list_warnings) == 1


@pytest.mark.parametrize(
    "external",
    [
        pytest.param(False, id="input-subfolder"),
        pytest.param(True, id="absolute-external-fileinputpath"),
    ],
)
def test_converter_single_step_reads_tables_from_fileinputpath(tmp_path, external):
    """``SUEWS_Converter_single`` on a structured run directory follows the same rule.

    A direct single-step call copies from ``FileInputPath`` and the root; the
    stray root copy no longer overwrites the table the run reads, and an
    absolute ``FileInputPath`` outside the run directory is read from where it
    points.
    """
    src_dir = tmp_path / "run"
    out_dir = tmp_path / "out"
    tables_dir = tmp_path / "ext_tables" if external else src_dir / "Input"
    _build_run_dir(
        "2020a",
        src_dir,
        tables_dir=tables_dir,
        file_input_path=f"{tables_dir.resolve().as_posix()}/"
        if external
        else "./Input/",
        file_output_path="./Output/",
    )
    lat_run = _add_stray_copies(src_dir, tables_dir)

    with pytest.warns(FutureWarning, match="convert_table"):
        table_mod.SUEWS_Converter_single(str(src_dir), str(out_dir), "2020a", "2021a")

    assert _site_lat(out_dir / "SUEWS_SiteSelect.txt") == lat_run
    # a table only FileInputPath holds is converted too
    assert (out_dir / "SUEWS_Veg.txt").is_file()


_RUN_SPELLINGS = [
    pytest.param("exact", id="exact"),
    pytest.param("lower-case-control", id="lower-case-control"),
    pytest.param("padded-fileinputpath", id="padded-fileinputpath"),
]


def _build_spelled_run_dir(src_dir: Path, spelling: str) -> None:
    """Build an ``Input/`` run whose control file or FileInputPath is spelt oddly.

    ``lower-case-control`` names the control file ``runcontrol.nml``, which
    the run's loader still opens; it needs a case-sensitive file system.
    ``padded-fileinputpath`` puts spaces around ``FileInputPath``.
    """
    _build_run_dir(
        "2020a",
        src_dir,
        tables_dir=src_dir / "Input",
        file_input_path=" ./Input/ "
        if spelling == "padded-fileinputpath"
        else "./Input/",
        file_output_path="./Output/",
    )
    if spelling == "lower-case-control":
        if (src_dir / "runcontrol.nml").exists():
            pytest.skip("case-insensitive file system: one spelling only")
        (src_dir / "RunControl.nml").rename(src_dir / "runcontrol.nml")


@pytest.mark.parametrize("spelling", _RUN_SPELLINGS)
def test_convert_table_reads_oddly_spelt_runs_like_the_loader(tmp_path, spelling):
    """Every entry point finds the control file and FileInputPath the same way.

    The tables come from ``Input/`` over a stray root copy, and the converted
    run has one control file, named ``RunControl.nml``.
    """
    src_dir = tmp_path / "run"
    out_dir = tmp_path / "out"
    _build_spelled_run_dir(src_dir, spelling)
    lat_run = _add_stray_copies(src_dir)

    convert_table(str(src_dir), str(out_dir), "2020a", "2024a", validate_profiles=False)

    assert _site_lat(out_dir / "Input" / "SUEWS_SiteSelect.txt") == lat_run
    controls = [
        p.name for p in out_dir.rglob("*") if p.name.lower() == "runcontrol.nml"
    ]
    assert controls == ["RunControl.nml"]
    # the run's loader finds the converted tables through the new control file
    dict_runcontrol = load_SUEWS_dict_ModConfig(out_dir / "RunControl.nml")
    assert (
        out_dir / dict_runcontrol["fileinputpath"] / "SUEWS_SiteSelect.txt"
    ).is_file()


def test_convert_table_refuses_a_run_without_fileinputpath(tmp_path):
    """A control file with no FileInputPath is refused before anything is written."""
    src_dir = tmp_path / "run"
    out_dir = tmp_path / "out"
    _build_input_run_dir(src_dir)
    path_rc = src_dir / "RunControl.nml"
    text = path_rc.read_text(encoding="utf-8")
    path_rc.write_text(
        "\n".join(
            line for line in text.splitlines() if "fileinputpath" not in line.lower()
        ),
        encoding="utf-8",
    )

    with pytest.raises(ValueError, match="sets no FileInputPath"):
        convert_table(
            str(src_dir), str(out_dir), "2020a", "2024a", validate_profiles=False
        )
    with pytest.raises(ValueError, match="sets no FileInputPath"):
        convert_table(
            str(src_dir), str(out_dir), "2020a", "2020a", validate_profiles=False
        )

    assert not out_dir.exists()


def test_converter_single_step_refuses_a_missing_source(tmp_path):
    """A misspelt source folder is refused, not read as an empty flat folder."""
    out_dir = tmp_path / "out"
    out_dir.mkdir()
    (out_dir / "SUEWS_SiteSelect.txt").write_text("keep\n", encoding="utf-8")
    out_before = _snapshot_dir_bytes(out_dir)

    with (
        pytest.warns(FutureWarning, match="convert_table"),
        pytest.raises(FileNotFoundError, match="not a directory"),
    ):
        table_mod.SUEWS_Converter_single(
            str(tmp_path / "no_such_run"), str(out_dir), "2020a", "2021a"
        )

    assert _snapshot_dir_bytes(out_dir) == out_before


@pytest.mark.parametrize("relative", [False, True], ids=["absolute", "relative"])
@pytest.mark.parametrize("spelling", _RUN_SPELLINGS)
def test_converter_single_step_rejects_output_in_source_input(
    tmp_path, monkeypatch, spelling, relative
):
    """A direct single step into the run's own FileInputPath writes nothing.

    The check reads ``FileInputPath`` as conversion does, so an odd spelling
    of the control file or of the path does not slip past it.
    """
    src_dir = tmp_path / "run"
    _build_spelled_run_dir(src_dir, spelling)
    (src_dir / "Input" / "RunControl.nml").write_text(
        "&runcontrol\nfilecode='x'\n/\n", encoding="utf-8"
    )
    _add_stray_copies(src_dir)
    src_before = _snapshot_dir_bytes(src_dir)

    if relative:
        monkeypatch.chdir(src_dir)
    dir_from, dir_to = (".", "Input") if relative else (src_dir, src_dir / "Input")

    with (
        pytest.warns(FutureWarning, match="convert_table"),
        pytest.raises(ValueError, match="source input directory"),
    ):
        table_mod.SUEWS_Converter_single(str(dir_from), str(dir_to), "2020a", "2021a")

    assert _snapshot_dir_bytes(src_dir) == src_before


def test_convert_table_stages_one_control_file_for_a_linked_alias(tmp_path):
    """A second name linked to RunControl.nml is not staged as a second file."""
    src_dir = tmp_path / "run"
    out_dir = tmp_path / "out"
    _build_input_run_dir(src_dir)
    path_alias = src_dir / "runcontrol.nml"
    if path_alias.exists():
        pytest.skip("case-insensitive file system: one spelling only")
    try:
        os.link(src_dir / "RunControl.nml", path_alias)
    except OSError:
        pytest.skip("hard links not supported here")

    list_warnings = convert_table(
        str(src_dir), str(out_dir), "2020a", "2024a", validate_profiles=False
    )

    controls = [
        p.name for p in out_dir.rglob("*") if p.name.lower() == "runcontrol.nml"
    ]
    assert controls == ["RunControl.nml"]
    # the alias holds the same bytes, so it is not worth a warning
    assert [w for w in list_warnings if str(path_alias) in w] == []


@pytest.mark.parametrize(
    "from_ver",
    [pytest.param("2024a", id="from-ver"), pytest.param(None, id="detected")],
)
def test_convert_to_yaml_ignores_stray_table_beside_runcontrol(tmp_path, from_ver):
    """The converted YAML carries the FileInputPath table, not a stray root copy.

    Reproduces gh#2649 through the public entry point, with the release given
    and with it detected after a failed direct load. The ignored copy is in
    the returned warnings, which ``suews convert --format json`` reports.
    """
    src_dir = tmp_path / "2024a"
    shutil.copytree(
        Path(__file__).resolve().parents[1] / "fixtures" / "legacy_format" / "2024a",
        src_dir,
    )
    lat_run = _site_lat(src_dir / "Input" / "SUEWS_SiteSelect.txt")
    shutil.copyfile(
        src_dir / "Input" / "SUEWS_SiteSelect.txt", src_dir / "SUEWS_SiteSelect.txt"
    )
    _set_site_lat(src_dir / "SUEWS_SiteSelect.txt", "10.0")
    out_yml = tmp_path / "config.yml"

    list_warnings = convert_to_yaml(
        str(src_dir / "RunControl.nml"), str(out_yml), from_ver=from_ver
    )

    payload = yaml.safe_load(out_yml.read_text(encoding="utf-8"))
    assert payload["sites"][0]["properties"]["lat"]["value"] == pytest.approx(lat_run)
    stray = src_dir / "SUEWS_SiteSelect.txt"
    (msg,) = [w for w in list_warnings if w.startswith(f"Ignoring {stray}:")]
    assert str(src_dir.resolve() / "Input" / "SUEWS_SiteSelect.txt") in msg


class _CurrentStdoutHandler(logging.StreamHandler):
    """Console handler bound dynamically to ``sys.stdout`` (like SuPy's default)."""

    def emit(self, record: logging.LogRecord) -> None:
        self.stream = sys.stdout
        super().emit(record)


def _invoke_suews_convert_with_console_logger(args: list[str]):
    """Run ``suews convert`` while SuPy's console logger writes INFO+ to stdout."""
    logger = table_mod.logger_supy
    orig_handlers = list(logger.handlers)
    orig_level = logger.level
    handler = _CurrentStdoutHandler()
    try:
        logger.handlers = [handler]
        logger.setLevel(logging.INFO)
        return CliRunner().invoke(cli, ["convert", *args])
    finally:
        logger.handlers = orig_handlers
        logger.setLevel(orig_level)


@pytest.mark.parametrize(
    "from_args",
    [
        pytest.param(["--from", "2024a"], id="explicit-from"),
        pytest.param([], id="auto-detected"),
    ],
)
def test_suews_convert_json_reports_ignored_stray_table(tmp_path, from_args):
    """``suews convert --format json`` emits pure JSON and lists the stray table once."""
    src_dir = tmp_path / "2024a"
    shutil.copytree(
        Path(__file__).resolve().parents[1] / "fixtures" / "legacy_format" / "2024a",
        src_dir,
    )
    lat_run = _site_lat(src_dir / "Input" / "SUEWS_SiteSelect.txt")
    shutil.copyfile(
        src_dir / "Input" / "SUEWS_SiteSelect.txt", src_dir / "SUEWS_SiteSelect.txt"
    )
    _set_site_lat(src_dir / "SUEWS_SiteSelect.txt", "10.0")
    out_yml = tmp_path / "config.yml"

    result = _invoke_suews_convert_with_console_logger([
        "--input",
        str(src_dir / "RunControl.nml"),
        "--output",
        str(out_yml),
        *from_args,
        "--format",
        "json",
    ])

    assert result.exit_code == 0, result.output
    envelope = json.loads(result.stdout)
    assert envelope["status"] == "warning"
    assert envelope["data"]["from_version"] == "2024a"
    payload = yaml.safe_load(out_yml.read_text(encoding="utf-8"))
    assert payload["sites"][0]["properties"]["lat"]["value"] == pytest.approx(lat_run)
    stray = str(src_dir / "SUEWS_SiteSelect.txt")
    assert len([w for w in envelope["warnings"] if stray in w]) == 1


def test_suews_convert_json_failed_autodetect_emits_pure_json(tmp_path):
    """Failed auto-detection in ``--format json`` emits a parseable error envelope."""
    src_dir = tmp_path / "empty_run"
    src_dir.mkdir()
    rc_path = src_dir / "RunControl.nml"
    rc_path.write_text('&RunControl\nFileInputPath="./Input/"\n/\n', encoding="utf-8")
    out_yml = tmp_path / "config.yml"

    result = _invoke_suews_convert_with_console_logger([
        "--input",
        str(rc_path),
        "--output",
        str(out_yml),
        "--format",
        "json",
    ])

    assert result.exit_code == 1
    envelope = json.loads(result.stdout)
    assert envelope["status"] == "error"


def test_convert_to_yaml_and_cli_accept_uppercase_runcontrol_nml(tmp_path):
    """``RUNCONTROL.NML`` is accepted by input classification, Python API and CLI."""
    src_dir = tmp_path / "2024a_upper"
    shutil.copytree(
        Path(__file__).resolve().parents[1] / "fixtures" / "legacy_format" / "2024a",
        src_dir,
    )
    # Two-step rename ensures the uppercase spelling is recorded even on
    # case-insensitive file systems.
    tmp_rc = src_dir / "_tmp_rc.nml"
    upper_rc = src_dir / "RUNCONTROL.NML"
    (src_dir / "RunControl.nml").rename(tmp_rc)
    tmp_rc.rename(upper_rc)

    lat_run = _site_lat(src_dir / "Input" / "SUEWS_SiteSelect.txt")
    shutil.copyfile(
        src_dir / "Input" / "SUEWS_SiteSelect.txt", src_dir / "SUEWS_SiteSelect.txt"
    )
    _set_site_lat(src_dir / "SUEWS_SiteSelect.txt", "10.0")
    stray = src_dir / "SUEWS_SiteSelect.txt"

    assert detect_input_type(upper_rc) == "nml"

    out_py = tmp_path / "py_config.yml"
    list_warnings = convert_to_yaml(str(upper_rc), str(out_py), from_ver="2024a")
    payload_py = yaml.safe_load(out_py.read_text(encoding="utf-8"))
    assert payload_py["sites"][0]["properties"]["lat"]["value"] == pytest.approx(lat_run)
    assert len([w for w in list_warnings if w.startswith(f"Ignoring {stray}:")]) == 1

    out_cli = tmp_path / "cli_config.yml"
    result = _invoke_suews_convert_with_console_logger([
        "--input",
        str(upper_rc),
        "--output",
        str(out_cli),
        "--from",
        "2024a",
        "--format",
        "json",
    ])
    assert result.exit_code == 0, result.output
    envelope = json.loads(result.stdout)
    assert len([w for w in envelope["warnings"] if str(stray) in w]) == 1
    payload_cli = yaml.safe_load(out_cli.read_text(encoding="utf-8"))
    assert payload_cli["sites"][0]["properties"]["lat"]["value"] == pytest.approx(
        lat_run
    )


@pytest.mark.parametrize(
    "has_control",
    [
        pytest.param(True, id="structured-run"),
        pytest.param(False, id="flat-no-control"),
    ],
)
def test_converter_single_step_rejects_same_root_dir(tmp_path, has_control):
    """A direct single step with ``fromDir == toDir`` is refused before writing."""
    src_dir = tmp_path / "run"
    if has_control:
        _build_input_run_dir(src_dir)
    else:
        src_dir.mkdir()
        fixture_src = _FIXTURE_ROOT / "2020a"
        if not (fixture_src / "SUEWS_SiteSelect.txt").exists():
            pytest.skip(f"legacy table fixture 2020a not vendored under {_FIXTURE_ROOT}")
        shutil.copyfile(
            fixture_src / "SUEWS_SiteSelect.txt", src_dir / "SUEWS_SiteSelect.txt"
        )
    src_before = _snapshot_dir_bytes(src_dir)

    with (
        pytest.warns(FutureWarning, match="convert_table"),
        pytest.raises(ValueError, match="resolves to source directory"),
    ):
        table_mod.SUEWS_Converter_single(str(src_dir), str(src_dir), "2020a", "2021a")

    assert _snapshot_dir_bytes(src_dir) == src_before


@pytest.mark.parametrize(
    ("from_ver", "to_ver"),
    [
        pytest.param("2020a", "2024a", id="chained-2020a-to-2024a"),
        pytest.param("2020a", "2020a", id="same-version-2020a"),
    ],
)
def test_convert_table_reused_output_dir_ignores_stale_files_and_symlinks(
    tmp_path, from_ver, to_ver
):
    """Reusing an existing ``toDir`` neither imports stale files nor moves symlink targets."""
    src_dir = tmp_path / "run"
    out_dir = tmp_path / "out"
    outside_dir = tmp_path / "outside"
    _build_input_run_dir(src_dir)
    # Remove CBLInput.nml from the source run so it is absent from all source dirs.
    (src_dir / "Input" / "CBLInput.nml").unlink()

    out_dir.mkdir()
    (out_dir / "Input").mkdir()
    outside_dir.mkdir()
    (out_dir / "SUEWS_Stale.txt").write_text("stale table\n", encoding="utf-8")
    (out_dir / "StaleOnly.nml").write_text("&stale\n/\n", encoding="utf-8")

    ext_cbl = outside_dir / "external_cbl.nml"
    ext_estm = outside_dir / "external_estm.nml"
    ext_estm_in = outside_dir / "external_estm_in.nml"
    ext_rc = outside_dir / "external_rc.nml"
    ext_cbl.write_text("&cbl\nkeep=1\n/\n", encoding="utf-8")
    ext_estm.write_text("&estminput\nTHEAT_FIX=99.\n/\n", encoding="utf-8")
    ext_estm_in.write_text("&estminput\nTHEAT_FIX=88.\n/\n", encoding="utf-8")
    ext_rc.write_text("&runcontrol\nfilecode='ext'\n/\n", encoding="utf-8")

    symlinks_created = False
    try:
        (out_dir / "CBLInput.nml").symlink_to(ext_cbl)
        (out_dir / "ESTMinput.nml").symlink_to(ext_estm)
        (out_dir / "Input" / "ESTMinput.nml").symlink_to(ext_estm_in)
        (out_dir / "RunControl.nml").symlink_to(ext_rc)
        symlinks_created = True
    except (NotImplementedError, OSError):
        pass
    outside_before = _snapshot_dir_bytes(outside_dir)

    with pytest.raises(ValueError, match="not empty"):
        convert_table(
            str(src_dir), str(out_dir), from_ver, to_ver, validate_profiles=False
        )

    assert _snapshot_dir_bytes(outside_dir) == outside_before
    assert (out_dir / "SUEWS_Stale.txt").is_file()
    assert (out_dir / "StaleOnly.nml").is_file()
    if symlinks_created:
        assert (out_dir / "RunControl.nml").is_symlink()
        assert (out_dir / "Input" / "ESTMinput.nml").is_symlink()
        assert ext_cbl.is_file()
        assert ext_estm.is_file()
        assert ext_estm_in.is_file()
        assert ext_rc.is_file()

    # Defence-in-depth: _write_run_output still replaces symlinks in place
    # without touching external targets when committing into a populated folder.
    staged_dir = tmp_path / "staged"
    staged_dir.mkdir()
    shutil.copyfile(src_dir / "RunControl.nml", staged_dir / "RunControl.nml")
    shutil.copyfile(
        src_dir / "Input" / "ESTMinput.nml", staged_dir / "ESTMinput.nml"
    )
    table_mod._write_run_output(
        staged_dir,
        out_dir,
        source_input_dir=src_dir / "Input",
        path_from_dir=src_dir,
    )
    assert _snapshot_dir_bytes(outside_dir) == outside_before
    assert not (out_dir / "RunControl.nml").is_symlink()
    assert not (out_dir / "Input" / "ESTMinput.nml").is_symlink()
    estm_out = f90nml.read(str(out_dir / "Input" / "ESTMinput.nml"))
    assert estm_out["estminput"]["theat_fix"] == pytest.approx(19.0)


def test_convert_table_same_release_tolerates_unreadable_stray_copy(tmp_path):
    """An unreadable stray root copy warns instead of aborting; unreadable selected source fails."""
    src_dir = tmp_path / "run"
    out_dir = tmp_path / "out"
    _build_input_run_dir(src_dir)
    selected_site = src_dir / "Input" / "SUEWS_SiteSelect.txt"
    stray_site = src_dir / "SUEWS_SiteSelect.txt"
    lat_run = _site_lat(selected_site)
    # Same byte size as the selected source so byte comparison must open it.
    shutil.copyfile(selected_site, stray_site)
    stray_site.chmod(0o000)
    try:
        try:
            with stray_site.open("rb"):
                pass
        except PermissionError:
            enforced = True
        else:
            enforced = False
        if not enforced:
            pytest.skip("file permissions not enforced in this environment")

        list_warnings = convert_table(
            str(src_dir), str(out_dir), "2020a", "2020a", validate_profiles=False
        )
        assert _site_lat(out_dir / "Input" / "SUEWS_SiteSelect.txt") == lat_run
        (msg,) = [w for w in list_warnings if w.startswith(f"Ignoring {stray_site}:")]
        assert "could not compare" in msg
        assert str(selected_site) in msg
    finally:
        stray_site.chmod(0o600)

    # Read errors on the selected FileInputPath source remain fatal.
    selected_site.chmod(0o000)
    try:
        with pytest.raises(PermissionError):
            convert_table(
                str(src_dir),
                str(tmp_path / "out_fail"),
                "2020a",
                "2020a",
                validate_profiles=False,
            )
    finally:
        selected_site.chmod(0o600)


def test_convert_table_reused_output_dir_regenerates_grid_layout_and_avoids_dangling_symlink(
    tmp_path,
):
    """``GridLayout<filecode>.nml`` is built in staging, not skipped for stale output or dangling links."""
    src_dir = tmp_path / "run"
    _build_input_run_dir(src_dir)
    rc_path = src_dir / "RunControl.nml"
    rc_text = rc_path.read_text(encoding="utf-8")
    assert "FileCode='test'" in rc_text
    rc_path.write_text(
        rc_text.replace("FileCode='test'", "FileCode='TestSite'"), encoding="utf-8"
    )

    fresh_out = tmp_path / "fresh"
    convert_table(
        str(src_dir), str(fresh_out), "2020a", "2024a", validate_profiles=False
    )
    expected_layout = (fresh_out / "Input" / "GridLayoutTestSite.nml").read_bytes()
    assert b"Placeholder GridLayout" in expected_layout

    # Non-empty distinct toDir is refused before modifying stale output or symlinks.
    reused_out = tmp_path / "reused"
    (reused_out / "Input").mkdir(parents=True)
    stale_layout = reused_out / "Input" / "GridLayoutTestSite.nml"
    stale_layout.write_text("&geom\nheight = 999.\n/\n", encoding="utf-8")
    with pytest.raises(ValueError, match="not empty"):
        convert_table(
            str(src_dir), str(reused_out), "2020a", "2024a", validate_profiles=False
        )
    assert stale_layout.read_text(encoding="utf-8") == "&geom\nheight = 999.\n/\n"

    # In-place conversion (fromDir == toDir) with a dangling symlink at
    # GridLayoutTestSite.nml regenerates the placeholder without writing outside.
    outside_dir = tmp_path / "outside"
    outside_dir.mkdir()
    outside_target = outside_dir / "should_not_exist.nml"
    inplace_run = tmp_path / "inplace_run"
    shutil.copytree(src_dir, inplace_run)
    try:
        (inplace_run / "Input" / "GridLayoutTestSite.nml").symlink_to(outside_target)
    except (NotImplementedError, OSError):
        return

    convert_table(
        str(inplace_run), str(inplace_run), "2020a", "2024a", validate_profiles=False
    )
    assert not outside_target.exists()
    assert not (inplace_run / "Input" / "GridLayoutTestSite.nml").is_symlink()
    assert (
        inplace_run / "Input" / "GridLayoutTestSite.nml"
    ).read_bytes() == expected_layout


@pytest.mark.parametrize(
    ("from_ver", "to_ver"),
    [
        pytest.param("2020a", "2024a", id="chained-2020a-to-2024a"),
        pytest.param("2020a", "2020a", id="same-version-2020a"),
    ],
)
def test_convert_table_rejects_directory_collision_before_replacing_runcontrol(
    tmp_path, from_ver, to_ver
):
    """An existing directory at a table destination fails before touching ``RunControl.nml``."""
    src_dir = tmp_path / "run"
    out_dir = tmp_path / "out"
    _build_input_run_dir(src_dir)
    (out_dir / "Input" / "SUEWS_SiteSelect.txt").mkdir(parents=True)
    prior_rc = out_dir / "RunControl.nml"
    prior_rc.write_text("&runcontrol\nfilecode='prior'\n/\n", encoding="utf-8")
    out_before = _snapshot_dir_bytes(out_dir)

    with pytest.raises(ValueError, match="not empty"):
        convert_table(
            str(src_dir), str(out_dir), from_ver, to_ver, validate_profiles=False
        )

    assert _snapshot_dir_bytes(out_dir) == out_before
    assert list((out_dir / "Input" / "SUEWS_SiteSelect.txt").iterdir()) == []

    # Defence-in-depth on _write_run_output: an existing directory at a planned
    # file slot fails with IsADirectoryError before replacing RunControl.nml.
    staged_dir = tmp_path / "staged"
    staged_dir.mkdir()
    shutil.copyfile(src_dir / "RunControl.nml", staged_dir / "RunControl.nml")
    shutil.copyfile(
        src_dir / "Input" / "SUEWS_SiteSelect.txt", staged_dir / "SUEWS_SiteSelect.txt"
    )
    with pytest.raises(IsADirectoryError, match="existing directory"):
        table_mod._write_run_output(
            staged_dir,
            out_dir,
            source_input_dir=src_dir / "Input",
            path_from_dir=src_dir,
        )
    assert _snapshot_dir_bytes(out_dir) == out_before


def test_converter_single_step_rejects_directory_collision_before_writing(tmp_path):
    """``SUEWS_Converter_single`` refuses a directory collision before touching ``toDir``."""
    src_dir = tmp_path / "run"
    out_dir = tmp_path / "out"
    _build_input_run_dir(src_dir)
    (out_dir / "SUEWS_SiteSelect.txt").mkdir(parents=True)
    prior_rc = out_dir / "RunControl.nml"
    prior_rc.write_text("&runcontrol\nfilecode='prior'\n/\n", encoding="utf-8")
    out_before = _snapshot_dir_bytes(out_dir)

    with (
        pytest.warns(FutureWarning, match="convert_table"),
        pytest.raises(IsADirectoryError, match="existing directory"),
    ):
        table_mod.SUEWS_Converter_single(str(src_dir), str(out_dir), "2020a", "2021a")

    assert _snapshot_dir_bytes(out_dir) == out_before
    assert list((out_dir / "SUEWS_SiteSelect.txt").iterdir()) == []


def test_convert_to_yaml_accepts_relative_uppercase_runcontrol_basename(
    tmp_path, monkeypatch
):
    """``convert_to_yaml("RUNCONTROL.NML", ...)`` works from inside a 2025a run directory."""
    src_dir = tmp_path / "2025a_upper"
    shutil.copytree(
        Path(__file__).resolve().parents[1] / "fixtures" / "legacy_format" / "2025a",
        src_dir,
    )
    tmp_rc = src_dir / "_tmp_rc.nml"
    upper_rc = src_dir / "RUNCONTROL.NML"
    (src_dir / "RunControl.nml").rename(tmp_rc)
    tmp_rc.rename(upper_rc)
    lat_run = _site_lat(src_dir / "Input" / "SUEWS_SiteSelect.txt")
    out_yml = tmp_path / "config.yml"

    monkeypatch.chdir(src_dir)
    convert_to_yaml("RUNCONTROL.NML", str(out_yml))

    payload = yaml.safe_load(out_yml.read_text(encoding="utf-8"))
    assert payload["sites"][0]["properties"]["lat"]["value"] == pytest.approx(lat_run)


def test_convert_to_yaml_accepts_uppercase_pickle_df_state(tmp_path):
    """Uppercase ``.PKL`` inputs are read as pickle rather than falling through to CSV."""
    old_csv = (
        Path(__file__).resolve().parents[1]
        / "fixtures"
        / "legacy_format"
        / "old_df_state.csv"
    )
    df = load_df_state_file(old_csv)
    pkl_path = tmp_path / "state.PKL"
    df.to_pickle(pkl_path)
    out_yml = tmp_path / "from_pkl.yml"

    assert detect_input_type(pkl_path) == "df_state"
    convert_to_yaml(str(pkl_path), str(out_yml))

    assert out_yml.is_file()
    payload = yaml.safe_load(out_yml.read_text(encoding="utf-8"))
    assert "sites" in payload


def test_suews_convert_json_autodetect_exception_emits_error_envelope(
    tmp_path, monkeypatch
):
    """An exception raised during version auto-detection still emits a JSON error envelope."""
    src_dir = tmp_path / "run"
    src_dir.mkdir()
    rc_path = src_dir / "RunControl.nml"
    rc_path.write_text('&RunControl\nFileInputPath="./Input/"\n/\n', encoding="utf-8")
    out_yml = tmp_path / "config.yml"

    def _boom(_path):
        raise PermissionError("cannot list input directory")

    monkeypatch.setattr("supy.cmd.table_converter.detect_table_version", _boom)

    result = _invoke_suews_convert_with_console_logger([
        "--input",
        str(rc_path),
        "--output",
        str(out_yml),
        "--format",
        "json",
    ])

    assert result.exit_code == 1
    envelope = json.loads(result.stdout)
    assert envelope["status"] == "error"
    assert any(
        "cannot list input directory" in entry["message"]
        for entry in envelope["errors"]
    )


@pytest.mark.parametrize(
    ("from_ver", "to_ver"),
    [
        pytest.param("2020a", "2024a", id="chained-2020a-to-2024a"),
        pytest.param("2020a", "2020a", id="same-version-2020a"),
    ],
)
def test_convert_table_refuses_non_empty_to_dir_with_stale_optional_file_and_allows_empty_or_inplace(
    tmp_path, from_ver, to_ver
):
    """Non-empty distinct ``toDir`` is refused; empty ``toDir`` and in-place ``fromDir == toDir`` succeed."""
    src_dir = tmp_path / "run"
    _build_input_run_dir(src_dir)

    # 1. Non-empty distinct toDir carrying a stale optional namelist is refused untouched.
    populated_out = tmp_path / "populated_out"
    (populated_out / "Input").mkdir(parents=True)
    stale_spartacus = populated_out / "Input" / "SUEWS_SPARTACUS.nml"
    stale_spartacus.write_text("&spartacus\nstale=1\n/\n", encoding="utf-8")
    before = _snapshot_dir_bytes(populated_out)

    with pytest.raises(ValueError, match="not empty"):
        convert_table(
            str(src_dir), str(populated_out), from_ver, to_ver, validate_profiles=False
        )
    assert _snapshot_dir_bytes(populated_out) == before

    # Same-release SUEWS_Converter_single inherits the non-empty toDir refusal.
    if from_ver == to_ver:
        with (
            pytest.warns(FutureWarning, match="convert_table"),
            pytest.raises(ValueError, match="not empty"),
        ):
            table_mod.SUEWS_Converter_single(
                str(src_dir), str(populated_out), from_ver, to_ver
            )
        assert _snapshot_dir_bytes(populated_out) == before

    # 2. Existing empty toDir is allowed.
    empty_out = tmp_path / "empty_out"
    empty_out.mkdir()
    convert_table(
        str(src_dir), str(empty_out), from_ver, to_ver, validate_profiles=False
    )
    assert (empty_out / "RunControl.nml").is_file()
    assert (empty_out / "Input" / "SUEWS_SiteSelect.txt").is_file()

    # 3. In-place conversion (fromDir == toDir) is allowed.
    inplace_dir = tmp_path / "inplace"
    shutil.copytree(src_dir, inplace_dir)
    convert_table(
        str(inplace_dir), str(inplace_dir), from_ver, to_ver, validate_profiles=False
    )
    assert (inplace_dir / "RunControl.nml").is_file()
    assert (inplace_dir / "Input" / "SUEWS_SiteSelect.txt").is_file()


@pytest.mark.parametrize(
    ("from_ver", "to_ver"),
    [
        pytest.param("2020a", "2024a", id="chained-2020a-to-2024a"),
        pytest.param("2020a", "2020a", id="same-version-2020a"),
    ],
)
def test_convert_table_rejects_self_colliding_planned_file_and_output_dir_before_writing(
    tmp_path, from_ver, to_ver
):
    """``FileOutputPath='./Input/SUEWS_SiteSelect.txt/'`` fails preflight before any directory or file write."""
    src_dir = tmp_path / "run"
    _build_run_dir(
        from_ver,
        src_dir,
        tables_dir=src_dir / "Input",
        file_input_path="./Input/",
        file_output_path="./Input/SUEWS_SiteSelect.txt/",
    )

    # Fresh toDir: no files or directories created on failure.
    out_dir = tmp_path / "out"
    with pytest.raises(IsADirectoryError, match="collides with a planned output directory"):
        convert_table(
            str(src_dir), str(out_dir), from_ver, to_ver, validate_profiles=False
        )
    assert not out_dir.exists()

    # In-place conversion: SUEWS_SiteSelect.txt already exists on disk as a regular
    # file, so preflight refuses it with NotADirectoryError before touching RunControl.nml.
    src_before = _snapshot_dir_bytes(src_dir)
    with pytest.raises(NotADirectoryError):
        convert_table(
            str(src_dir), str(src_dir), from_ver, to_ver, validate_profiles=False
        )
    assert _snapshot_dir_bytes(src_dir) == src_before

    # In-place 2020a -> 2024a where the colliding path is a newly generated file
    # (GridLayouttest.nml does not exist in 2020a yet) hits the planned-directory check.
    if (from_ver, to_ver) == ("2020a", "2024a"):
        gen_dir = tmp_path / "run_generated_collision"
        _build_run_dir(
            "2020a",
            gen_dir,
            tables_dir=gen_dir / "Input",
            file_input_path="./Input/",
            file_output_path="./Input/GridLayouttest.nml/",
        )
        gen_before = _snapshot_dir_bytes(gen_dir)
        with pytest.raises(
            IsADirectoryError, match="collides with a planned output directory"
        ):
            convert_table(
                str(gen_dir), str(gen_dir), "2020a", "2024a", validate_profiles=False
            )
        assert _snapshot_dir_bytes(gen_dir) == gen_before


def test_place_output_file_replaces_atomically_without_mutating_hardlink_target(tmp_path):
    """``_place_output_file`` publishes via same-dir temp + ``os.replace`` so hard links stay intact."""
    src_dir = tmp_path / "staging"
    dst_dir = tmp_path / "dest"
    ext_dir = tmp_path / "external"
    src_dir.mkdir()
    dst_dir.mkdir()
    ext_dir.mkdir()

    src_file = src_dir / "SUEWS_SiteSelect.txt"
    src_file.write_text("new-converted-content\n", encoding="utf-8")

    ext_original = ext_dir / "original.txt"
    ext_original.write_text("original-keep-me\n", encoding="utf-8")
    dst_hardlink = dst_dir / "SUEWS_SiteSelect.txt"
    try:
        os.link(ext_original, dst_hardlink)
    except (NotImplementedError, OSError) as exc:
        pytest.skip(f"Hard links unavailable on this platform: {exc}")
    orig_inode = ext_original.stat().st_ino

    table_mod._place_output_file(src_file, dst_hardlink)

    assert not src_file.exists()
    assert dst_hardlink.read_text(encoding="utf-8") == "new-converted-content\n"
    assert ext_original.read_text(encoding="utf-8") == "original-keep-me\n"
    assert ext_original.stat().st_ino == orig_inode
    assert dst_hardlink.stat().st_ino != orig_inode
    assert not list(dst_dir.glob("*.tmp"))

    # Also verify atomic symlink replacement leaves the external target intact.
    src_file2 = src_dir / "SUEWS_Soil.txt"
    src_file2.write_text("new-soil-content\n", encoding="utf-8")
    ext_symlink_target = ext_dir / "symlink_target.txt"
    ext_symlink_target.write_text("symlink-keep-me\n", encoding="utf-8")
    dst_symlink = dst_dir / "SUEWS_Soil.txt"
    try:
        dst_symlink.symlink_to(ext_symlink_target)
    except (NotImplementedError, OSError):
        return
    table_mod._place_output_file(src_file2, dst_symlink)
    assert not dst_symlink.is_symlink()
    assert dst_symlink.read_text(encoding="utf-8") == "new-soil-content\n"
    assert ext_symlink_target.read_text(encoding="utf-8") == "symlink-keep-me\n"
    assert not list(dst_dir.glob("*.tmp"))


def test_convert_table_reused_debug_dir_isolates_run_and_never_follows_preexisting_symlinks(
    tmp_path,
):
    """Reusing ``debug_dir`` creates an isolated ``run_*`` subdirectory and leaves symlinks untouched."""
    src_dir = tmp_path / "run"
    out_dir = tmp_path / "out"
    debug_dir = tmp_path / "debug_reused"
    outside_dir = tmp_path / "outside"
    _build_input_run_dir(src_dir)
    outside_dir.mkdir()
    victim = outside_dir / "victim.txt"
    victim.write_text("do-not-modify\n", encoding="utf-8")

    (debug_dir / "temp1").mkdir(parents=True)
    try:
        (debug_dir / "temp1" / "SUEWS_SiteSelect.txt").symlink_to(victim)
        (debug_dir / "temp1" / "RunControl.nml").symlink_to(victim)
    except (NotImplementedError, OSError) as exc:
        pytest.skip(f"Symlink creation unavailable on this platform: {exc}")

    convert_table(
        str(src_dir),
        str(out_dir),
        "2020a",
        "2024a",
        debug_dir=str(debug_dir),
        validate_profiles=False,
    )

    assert victim.read_text(encoding="utf-8") == "do-not-modify\n"
    run_dirs = sorted(p for p in debug_dir.glob("run_*") if p.is_dir())
    assert len(run_dirs) == 1
    assert (run_dirs[0] / "temp1" / "RunControl.nml").is_file()
    assert any(run_dirs[0].glob("step_*"))
    assert (out_dir / "Input" / "SUEWS_SiteSelect.txt").is_file()


@pytest.mark.parametrize("ver", ["2024a", "2025a"])
def test_convert_table_same_version_2024a_plus_generates_missing_grid_layout(
    tmp_path, ver
):
    """Same-version copy for ``2024a+`` creates ``GridLayout<filecode>.nml`` when absent."""
    fixture_root = Path(__file__).resolve().parents[1] / "fixtures" / "legacy_format" / ver
    if not (fixture_root / "RunControl.nml").is_file():
        pytest.skip(f"legacy_format fixture {ver} not present")

    src_dir = tmp_path / f"src_{ver}"
    shutil.copytree(fixture_root, src_dir)
    for layout in (src_dir / "Input").glob("GridLayout*.nml"):
        layout.unlink()

    out_dir = tmp_path / f"out_{ver}"
    convert_table(str(src_dir), str(out_dir), ver, ver, validate_profiles=False)

    out_rc = f90nml.read(str(out_dir / "RunControl.nml"))["runcontrol"]
    expected_grid = out_dir / "Input" / f"GridLayout{out_rc['filecode']}.nml"
    assert expected_grid.is_file()
    assert "Placeholder GridLayout" in expected_grid.read_text(encoding="utf-8")

    # Same-release SUEWS_Converter_single also generates missing GridLayout for 2024a+.
    single_out = tmp_path / f"single_out_{ver}"
    with pytest.warns(FutureWarning, match="convert_table"):
        table_mod.SUEWS_Converter_single(str(src_dir), str(single_out), ver, ver)
    single_grid = single_out / "Input" / f"GridLayout{out_rc['filecode']}.nml"
    assert single_grid.is_file()
    assert "Placeholder GridLayout" in single_grid.read_text(encoding="utf-8")


def test_convert_table_rejects_case_only_planned_collision(tmp_path):
    """``FileOutputPath='./Input/gridlayouttest.nml/'`` collides with generated
    ``GridLayouttest.nml`` on all platforms and fails before replacing ``RunControl.nml``."""
    assert table_mod._planned_path_key(
        tmp_path / "Input" / "GridLayoutTest.nml", tmp_path
    ) == ("input", "gridlayouttest.nml")

    gen_dir = tmp_path / "run_case_collision"
    _build_run_dir(
        "2020a",
        gen_dir,
        tables_dir=gen_dir / "Input",
        file_input_path="./Input/",
        file_output_path="./Input/gridlayouttest.nml/",
    )
    gen_before = _snapshot_dir_bytes(gen_dir)

    with pytest.raises(
        IsADirectoryError, match="collides with a planned output directory"
    ):
        convert_table(
            str(gen_dir), str(gen_dir), "2020a", "2024a", validate_profiles=False
        )
    assert _snapshot_dir_bytes(gen_dir) == gen_before


def test_convert_to_yaml_autodetects_2025a_with_padded_fileinputpath(tmp_path):
    """``convert_to_yaml(..., from_ver=None)`` handles a ``2025a`` run with padded ``FileInputPath``."""
    fixture_2025a = (
        Path(__file__).resolve().parents[1] / "fixtures" / "legacy_format" / "2025a"
    )
    if not (fixture_2025a / "RunControl.nml").is_file():
        pytest.skip("legacy_format/2025a fixture not present")

    src_dir = tmp_path / "run_2025a_padded"
    shutil.copytree(fixture_2025a, src_dir)
    rc_path = src_dir / "RunControl.nml"
    rc_text = rc_path.read_text(encoding="utf-8")
    padded = re.sub(
        r"(FileInputPath\s*=\s*['\"])([^'\"]+)(['\"])",
        r"\1 \2 \3",
        rc_text,
        count=1,
        flags=re.IGNORECASE,
    )
    assert padded != rc_text
    rc_path.write_text(padded, encoding="utf-8")

    # Inject an out-of-range legacy initial albedo (below deciduous [albmin, albmax])
    # to confirm auto-detected 2025a staging relaxes strict_initial_state_bounds
    # identically to explicit from_ver="2025a".
    ic_path = src_dir / "Input" / "InitialConditionsKc_2011.nml"
    ic_text = ic_path.read_text(encoding="utf-8")
    ic_updated = re.sub(r"\n/\s*$", "\nalbdectr0=0.05\n/\n", ic_text)
    assert ic_updated != ic_text
    ic_path.write_text(ic_updated, encoding="utf-8")

    out_auto = tmp_path / "auto.yml"
    out_explicit = tmp_path / "explicit.yml"
    convert_to_yaml(str(rc_path), str(out_auto), from_ver=None, validate_profiles=False)
    convert_to_yaml(
        str(rc_path), str(out_explicit), from_ver="2025a", validate_profiles=False
    )

    assert out_auto.is_file()
    assert out_explicit.is_file()
    auto_doc = yaml.safe_load(out_auto.read_text(encoding="utf-8"))
    explicit_doc = yaml.safe_load(out_explicit.read_text(encoding="utf-8"))
    assert auto_doc["sites"] == explicit_doc["sites"]
    assert auto_doc["model"]["physics"] == explicit_doc["model"]["physics"]
    assert auto_doc.get("strict_initial_state_bounds") is False
    assert (
        auto_doc.get("strict_initial_state_bounds")
        == explicit_doc.get("strict_initial_state_bounds")
    )

    from supy.data_model.core import SUEWSConfig

    auto_cfg = SUEWSConfig.from_yaml(out_auto)
    explicit_cfg = SUEWSConfig.from_yaml(out_explicit)
    assert auto_cfg.strict_initial_state_bounds is False
    assert explicit_cfg.strict_initial_state_bounds is False
