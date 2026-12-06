"""Path containment tests for ``convert_table`` and ``convert_to_yaml``.

Verifies that ``convert_table`` never writes converted tables outside ``toDir``
when ``RunControl.nml`` carries an external ``FileInputPath`` (absolute,
parent-relative ``../``, or Windows drive/UNC path), while leaving
``FileOutputPath`` untouched so downstream callers such as ``convert_to_yaml``
preserve the user's configured output destination.
"""

from pathlib import Path
import shutil

import f90nml
import pytest
import yaml

from supy.util.converter import convert_table, convert_to_yaml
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
    assert any(debug_dir.glob("step_*"))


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

    converted_site_select = proj_dir / "Input" / "SUEWS_SiteSelect.txt"
    assert converted_site_select.is_file()
    assert (
        converted_site_select.read_bytes()
        != shared_before[Path("SUEWS_SiteSelect.txt")]
    )

    out_rc = f90nml.read(str(proj_dir / "RunControl.nml"))["runcontrol"]
    assert out_rc["fileinputpath"] == "./Input/"
    assert out_rc["fileoutputpath"] == abs_output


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

    convert_table(
        str(src_dir),
        str(out_dir),
        from_ver,
        to_ver,
        validate_profiles=False,
    )

    assert _snapshot_dir_bytes(src_input) == source_before
    converted_site_select = out_dir / "Input_input" / "SUEWS_SiteSelect.txt"
    assert converted_site_select.is_file()
    assert (
        converted_site_select.read_bytes()
        != source_before[Path("SUEWS_SiteSelect.txt")]
    )

    out_rc = f90nml.read(str(out_dir / "RunControl.nml"))["runcontrol"]
    assert out_rc["fileinputpath"] == "./Input_input/"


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

    convert_table(
        str(src_dir),
        str(out_dir),
        from_ver,
        to_ver,
        validate_profiles=False,
    )

    assert _snapshot_dir_bytes(outside_victim) == victim_before
    assert (out_dir / "Input_input" / "SUEWS_SiteSelect.txt").is_file()
    out_rc = f90nml.read(str(out_dir / "RunControl.nml"))["runcontrol"]
    assert out_rc["fileinputpath"] == "./Input_input/"
    assert (
        (out_dir / out_rc["fileinputpath"]).resolve().is_relative_to(out_dir.resolve())
    )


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


def _record_warnings(monkeypatch) -> list[str]:
    """Capture the converter's warnings about ignored source files."""
    messages: list[str] = []
    original = table_mod.logger_supy.warning

    def _warning(msg, *args, **kwargs):
        if str(msg).startswith("Ignoring "):
            messages.append(str(msg))
        return original(msg, *args, **kwargs)

    monkeypatch.setattr(table_mod.logger_supy, "warning", _warning)
    return messages


def _add_stray_copies(src_dir: Path) -> float:
    """Put differing copies of a table and a namelist beside RunControl.nml.

    Also moves ``CBLInput.nml`` out of ``Input/`` so the root holds the only
    copy. Returns the ``lat`` the run reads.
    """
    lat_run = _site_lat(src_dir / "Input" / "SUEWS_SiteSelect.txt")
    shutil.copyfile(
        src_dir / "Input" / "SUEWS_SiteSelect.txt", src_dir / "SUEWS_SiteSelect.txt"
    )
    _set_site_lat(src_dir / "SUEWS_SiteSelect.txt", "10.0")
    estm = (src_dir / "Input" / "ESTMinput.nml").read_text(encoding="utf-8")
    assert "THEAT_FIX  = 19." in estm
    (src_dir / "ESTMinput.nml").write_text(
        estm.replace("THEAT_FIX  = 19.", "THEAT_FIX  = 5."), encoding="utf-8"
    )
    (src_dir / "Input" / "CBLInput.nml").rename(src_dir / "CBLInput.nml")
    return lat_run


@pytest.mark.parametrize(
    ("from_ver", "to_ver", "stray_names"),
    [
        pytest.param(
            "2020a",
            "2024a",
            ("SUEWS_SiteSelect.txt", "ESTMinput.nml"),
            id="chained-2020a-to-2024a",
        ),
        # The same-release copy takes only namelists from the root.
        pytest.param("2020a", "2020a", ("ESTMinput.nml",), id="same-version-2020a"),
    ],
)
def test_convert_table_reads_tables_from_fileinputpath_over_root(
    tmp_path, monkeypatch, from_ver, to_ver, stray_names
):
    """A stray copy beside RunControl.nml does not replace the FileInputPath one.

    The run reads tables and namelists from ``FileInputPath``, so conversion
    uses those copies and reports each ignored root copy that differs
    (gh#2649). A namelist only the root has is still used, without a warning.
    """
    src_dir = tmp_path / "run"
    out_dir = tmp_path / "out"
    _build_run_dir(
        "2020a",
        src_dir,
        tables_dir=src_dir / "Input",
        file_input_path="./Input/",
        file_output_path="./Output/",
    )
    lat_run = _add_stray_copies(src_dir)
    warnings = _record_warnings(monkeypatch)

    convert_table(str(src_dir), str(out_dir), from_ver, to_ver, validate_profiles=False)

    assert _site_lat(out_dir / "Input" / "SUEWS_SiteSelect.txt") == lat_run
    estm_out = f90nml.read(str(out_dir / "Input" / "ESTMinput.nml"))
    assert estm_out["estminput"]["theat_fix"] == pytest.approx(19.0)
    assert (out_dir / "Input" / "CBLInput.nml").is_file()
    expected = [
        f"Ignoring {src_dir / name}: it differs from {src_dir / 'Input' / name}"
        for name in sorted(stray_names)
    ]
    assert sorted(msg.split(", which is")[0] for msg in warnings) == expected


def test_convert_table_identical_root_copy_is_not_a_warning(tmp_path, monkeypatch):
    """A root copy with the same bytes as the FileInputPath one is not reported."""
    src_dir = tmp_path / "run"
    _build_run_dir(
        "2020a",
        src_dir,
        tables_dir=src_dir / "Input",
        file_input_path="./Input/",
        file_output_path="./Output/",
    )
    shutil.copyfile(
        src_dir / "Input" / "SUEWS_SiteSelect.txt", src_dir / "SUEWS_SiteSelect.txt"
    )
    warnings = _record_warnings(monkeypatch)

    convert_table(
        str(src_dir), str(tmp_path / "out"), "2020a", "2024a", validate_profiles=False
    )

    assert warnings == []


def _case_sensitive_fs(directory: Path) -> bool:
    """Return True when ``directory`` can hold names differing only in case."""
    probe_lower, probe_upper = directory / "case_probe", directory / "CASE_PROBE"
    probe_lower.write_text("a", encoding="utf-8")
    probe_upper.write_text("b", encoding="utf-8")
    sensitive = probe_lower.read_text(encoding="utf-8") == "a"
    for path in (probe_lower, probe_upper):
        path.unlink(missing_ok=True)
    return sensitive


def test_select_source_files_precedence_and_staged_names(tmp_path, monkeypatch):
    """Precedence, rule-name staging and reporting in ``_select_source_files``.

    FileInputPath wins for tables, the root ``RunControl.nml`` wins for the
    control file, a root-only file is a fallback, and each file staged under
    a name the conversion rules know is staged under the rules' spelling.
    """
    root = tmp_path / "run"
    input_dir = root / "Input"
    input_dir.mkdir(parents=True)
    (root / "RunControl.nml").write_text("&runcontrol\n/\n", encoding="utf-8")
    (input_dir / "RunControl.nml").write_text(
        "&runcontrol\nfilecode='x'\n/\n", encoding="utf-8"
    )
    (input_dir / "suews_veg.txt").write_text("input\n", encoding="utf-8")
    (root / "SUEWS_Veg.txt").write_text("root\n", encoding="utf-8")
    (root / "SUEWS_Water.txt").write_text("root only\n", encoding="utf-8")
    warnings = _record_warnings(monkeypatch)

    selected = table_mod._select_source_files(input_dir, root, ("SUEWS_*.txt", "*.nml"))

    assert [(p.resolve(), name) for p, name in selected] == [
        ((root / "RunControl.nml").resolve(), "RunControl.nml"),
        ((input_dir / "suews_veg.txt").resolve(), "SUEWS_Veg.txt"),
        ((root / "SUEWS_Water.txt").resolve(), "SUEWS_Water.txt"),
    ]
    assert len(warnings) == 2


def test_select_source_files_keeps_exact_root_runcontrol(tmp_path, monkeypatch):
    """Of two root control-file spellings, the exact ``RunControl.nml`` is used.

    Conversion reads ``FileInputPath`` from ``RunControl.nml``, so the staged
    control file must be that one, not another spelling sorting after it.
    """
    root = tmp_path / "run"
    root.mkdir()
    if not _case_sensitive_fs(root):
        pytest.skip("file system cannot hold names differing only in case")
    (root / "RunControl.nml").write_text("&runcontrol\n/\n", encoding="utf-8")
    (root / "runcontrol.nml").write_text(
        "&runcontrol\nfilecode='other'\n/\n", encoding="utf-8"
    )
    warnings = _record_warnings(monkeypatch)

    selected = table_mod._select_source_files(root / "Input", root, ("*.nml",))

    assert selected == [(root / "RunControl.nml", "RunControl.nml")]
    assert [msg.split(":")[0] for msg in warnings] == [
        f"Ignoring {root / 'runcontrol.nml'}"
    ]


def test_select_source_files_reports_case_only_duplicates_in_input(
    tmp_path, monkeypatch
):
    """Two input tables whose names differ only in case: one used, one reported."""
    root = tmp_path / "run"
    input_dir = root / "Input"
    input_dir.mkdir(parents=True)
    if not _case_sensitive_fs(input_dir):
        pytest.skip("file system cannot hold names differing only in case")
    (input_dir / "SUEWS_Veg.txt").write_text("upper\n", encoding="utf-8")
    (input_dir / "suews_veg.txt").write_text("lower\n", encoding="utf-8")
    warnings = _record_warnings(monkeypatch)

    selected = table_mod._select_source_files(input_dir, root, ("*.nml",))

    assert selected == [(input_dir / "SUEWS_Veg.txt", "SUEWS_Veg.txt")]
    assert len(warnings) == 1
    assert warnings[0].startswith(f"Ignoring {input_dir / 'suews_veg.txt'}:")


def test_convert_table_migrates_lowercase_input_table_shadowing_root_copy(
    tmp_path, monkeypatch
):
    """A lower-case FileInputPath table beside a stray root copy is migrated.

    The input bytes are staged under the rules' spelling, so the chained
    conversion adds the new columns to them instead of to a placeholder.
    """
    src_dir = tmp_path / "run"
    out_dir = tmp_path / "out"
    _build_run_dir(
        "2020a",
        src_dir,
        tables_dir=src_dir / "Input",
        file_input_path="./Input/",
        file_output_path="./Output/",
    )
    if not _case_sensitive_fs(src_dir):
        pytest.skip("file system cannot hold names differing only in case")
    lat_run = _site_lat(src_dir / "Input" / "SUEWS_SiteSelect.txt")
    shutil.copyfile(
        src_dir / "Input" / "SUEWS_SiteSelect.txt", src_dir / "SUEWS_SiteSelect.txt"
    )
    _set_site_lat(src_dir / "SUEWS_SiteSelect.txt", "10.0")
    (src_dir / "Input" / "SUEWS_SiteSelect.txt").rename(
        src_dir / "Input" / "suews_siteselect.txt"
    )
    _record_warnings(monkeypatch)

    convert_table(str(src_dir), str(out_dir), "2020a", "2025a", validate_profiles=False)

    siteselect = [
        p
        for p in (out_dir / "Input").iterdir()
        if p.name.lower() == "suews_siteselect.txt"
    ]
    assert [p.name for p in siteselect] == ["SUEWS_SiteSelect.txt"]
    assert _site_lat(siteselect[0]) == lat_run
    header = siteselect[0].read_text(encoding="utf-8").splitlines()[1].split()
    assert "n_buildings" in header


@pytest.mark.parametrize(
    "from_ver",
    [pytest.param("2024a", id="from-ver"), pytest.param(None, id="detected")],
)
def test_convert_to_yaml_ignores_stray_table_beside_runcontrol(tmp_path, from_ver):
    """The converted YAML carries the FileInputPath table, not a stray root copy.

    Reproduces gh#2649 through the public entry point, with the release given
    and with it detected after a failed direct load.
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

    convert_to_yaml(str(src_dir / "RunControl.nml"), str(out_yml), from_ver=from_ver)

    payload = yaml.safe_load(out_yml.read_text(encoding="utf-8"))
    assert payload["sites"][0]["properties"]["lat"]["value"] == pytest.approx(lat_run)
