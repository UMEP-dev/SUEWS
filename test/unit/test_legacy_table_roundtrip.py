"""Faithful round-trip: legacy SUEWS tables -> 2025a tables -> legacy tables.

Exercises the reverse table converter
(:mod:`supy.util.converter.table.reverse`): a legacy table set is converted
forward to the current ``2025a`` schema, captured, and regenerated back to its
original version, then compared against the (cleaned) source.

Faithfulness is asserted at the *data* level -- identical column set, identical
column order, identical per-``Code`` values (numeric tolerance for the forward
converter's float reformatting, e.g. ``4.11e6`` <-> ``4110000.0``). This is the
guarantee that matters for re-running the historical Fortran, which reads these
tables positionally with a list-directed (format-free) parse.

Fixtures are the canonical KCL parameter tables (no forcing) vendored under
``test/fixtures/legacy_tables/<ver>/`` (see that README for provenance), so the
test is self-contained under the standard CI checkout. ``2018b`` is the
narrowest delta on the chain (one captured delete) and ``2016a`` the widest
(173 adds, root layout).
"""
from pathlib import Path
import shutil

import f90nml
import pandas as pd
import pytest
from quick_yaml import read_yaml

pytest.importorskip("supy")
from supy._load import (  # noqa: PLC2701
    convert_pipe_capacity_unit,
    load_InitialCond_grid_df,
)
from supy.data_model.core.config import SUEWSConfig
from supy.util.converter.table.legacy import (
    LegacyTableParseError,
    parse_legacy_table_text,
)
import supy.util.converter.table.reverse as R
from supy.util.converter.table.table import (
    add_var,
    clean_legacy_table,
    convert_table,
)
from supy.util.converter.table.table_writer import FREED_POSITIONS, df_state_to_tables

# Nature axis (gh#1300): exercises the converter / pandas / pydantic surface,
# not compiled physics.
pytestmark = [pytest.mark.unit, pytest.mark.contract("C-MIGRATE", "C-ROUNDTRIP")]

# Vendored parameter tables (no forcing) -- see the fixture README.
# Self-contained so the test runs under the standard (shallow) CI checkout,
# rather than extracting from a git tag.
_FIXTURE_ROOT = Path(__file__).resolve().parents[1] / "fixtures" / "legacy_tables"

# Every version with vendored fixtures. The two anchors run in the normal CI
# tier; the rest carry the ``slow`` marker (full matrix runs in the ``all``
# tier and locally). Each of these tests is a few CPU seconds, so the marker
# states its reason: it is a run-count policy, not a per-test cost.
_ANCHOR_VERSIONS = ["2016a", "2018b"]
_NON_ANCHOR_SLOW = pytest.mark.slow(
    reason="non-anchor legacy version: the anchors cover routine tiers, the full matrix runs in the all tier"
)
_ALL_VERSIONS = [
    "2016a",
    "2017a",
    "2017b",
    "2018a",
    "2018b",
    "2018c",
    "2019a",
    "2019b",
    "2020a",
]
_MATRIX = [
    ver if ver in _ANCHOR_VERSIONS else pytest.param(ver, marks=_NON_ANCHOR_SLOW)
    for ver in _ALL_VERSIONS
]


def _extract_legacy_tables(ver: str, dest: Path) -> Path:
    """Copy the vendored ``<ver>`` parameter-table fixture into ``dest``."""
    src = _FIXTURE_ROOT / ver
    if not (src / "RunControl.nml").exists():
        pytest.skip(f"legacy table fixture {ver} not vendored under {_FIXTURE_ROOT}")
    dest.mkdir(parents=True, exist_ok=True)
    for f in src.iterdir():
        if f.is_file():
            shutil.copyfile(f, dest / f.name)
    return dest


@pytest.fixture(scope="session")
def legacy_tables():
    """Resolve a vendored legacy table set, read-only, without copying it.

    Every caller here only reads the fixture set: ``convert_table`` and
    ``reverse_convert_table`` copy their input into a working directory before
    touching it, and ``capture_legacy_extras`` reads. The one test that edits
    its input (``test_conversion_rejects_malformed_table_before_output``) takes
    its own copy through ``_extract_legacy_tables``, as does the gh#1522
    regression beside it. Resolving instead of copying removes one
    whole-directory copy per parametrised case, which is cheap on a Unix
    filesystem and not on NTFS.
    """

    def _resolve(ver: str) -> Path:
        src = _FIXTURE_ROOT / ver
        if not (src / "RunControl.nml").exists():
            pytest.skip(f"legacy table fixture {ver} not vendored under {_FIXTURE_ROOT}")
        return src

    return _resolve


@pytest.fixture(scope="session")
def forward_converted(tmp_path_factory, legacy_tables):
    """The ``2025a`` table set forward-converted from ``ver``, once per session.

    ``convert_table(<ver>, "2025a")`` is deterministic and its output is read,
    never written to, by every caller below (``df_state_to_tables`` copies the
    template out before touching it). Converting once per version instead of
    once per test removes the chained per-step directory rewrite -- up to ten
    read-modify-write passes over the whole table set for ``2016a`` -- from
    every parametrised case that only needs the result.
    """
    cache: dict[str, Path] = {}

    def _convert(ver: str) -> Path:
        if ver not in cache:
            dest = tmp_path_factory.mktemp(f"fwd-{ver}-")
            convert_table(
                str(legacy_tables(ver)), str(dest), ver, "2025a", validate_profiles=False
            )
            cache[ver] = dest
        return cache[ver]

    return _convert


def _num(token: str):
    try:
        return float(token)
    except (TypeError, ValueError):
        return None


def _values_equal(a: str, b: str) -> bool:
    na, nb = _num(a), _num(b)
    if na is not None and nb is not None:
        return abs(na - nb) <= 1e-6 * max(1.0, abs(na), abs(nb))
    return a == b


# Columns where the modern data model canonicalises the legacy ``-999``
# "unset / derive internally" sentinel to an explicit default on the YAML leg
# (e.g. ``faibldg: None -> 0.3`` in ``to_df_state``). Exempted only in the
# through-YAML round-trip; the table-only round-trip stays strict.
_SENTINEL_CANONICALISED_COLS = {"FAI_Bldgs", "FAI_DecTr", "FAI_EveTr"}


def _compare_table(
    path_expected: Path, path_actual: Path, sentinel_defaults_ok: bool = False
) -> list[str]:
    """Return a list of faithfulness violations (empty == faithful)."""
    he, re_ = R._read_table(path_expected)
    ha, ra = R._read_table(path_actual)
    issues: list[str] = []
    if he != ha:
        issues.append(
            f"header mismatch (order_ok={he == ha}): "
            f"expected_only={[c for c in he if c not in ha]} "
            f"actual_only={[c for c in ha if c not in he]}"
        )
    common = [c for c in he if c in ha]
    de = {r[0]: r for r in re_}
    da = {r[0]: r for r in ra}
    if set(de) != set(da):
        issues.append(
            f"Code set mismatch: expected_only={set(de) - set(da)} "
            f"actual_only={set(da) - set(de)}"
        )
    for code in set(de) & set(da):
        for col in common:
            ie, ia = he.index(col), ha.index(col)
            ve = de[code][ie] if len(de[code]) > ie else None
            va = da[code][ia] if len(da[code]) > ia else None
            if not _values_equal(ve, va):
                if (
                    sentinel_defaults_ok
                    and col in _SENTINEL_CANONICALISED_COLS
                    and _num(ve) == -999
                ):
                    continue
                issues.append(f"value Code {code} {col}: expected={ve} actual={va}")
    return issues


def _codes(rows: list[list[str]]) -> list[str]:
    return [row[0] for row in rows]


def test_legacy_table_parser_normalises_fortran_style_tables():
    """Parser follows the old Fortran table contract, not CSV inference."""
    raw = (
        "\t1\t2\t3\t! ordinal header for humans\n"
        "Code\tA\tB\t! names\n"
        "\n"
        "10\t1\t2\t! inline comment\n"
        "11   3   4\n"
        "-9\n"
        "12 5 6\n"
    )

    table = parse_legacy_table_text(raw, source="inline")

    assert table.headers == ["Code", "A", "B"]
    assert table.rows == [["10", "1", "2"], ["11", "3", "4"]]
    assert table.codes == ["10", "11"]
    assert table.to_text() == "1 2 3\nCode A B\n10 1 2\n11 3 4\n"


@pytest.mark.parametrize(
    ("row", "message", "allow_trailing_fields"),
    [
        ("10 1\n", "expected 3 fields, got 2", True),
        ("10 1 2 3\n", "expected 3 fields, got 4", False),
    ],
)
def test_legacy_table_parser_rejects_malformed_rows(
    row, message, allow_trailing_fields
):
    """Rows that Fortran would not map positionally are rejected."""
    raw = "1 2 3\nCode A B\n" + row

    with pytest.raises(LegacyTableParseError, match=message):
        parse_legacy_table_text(
            raw,
            source="bad-table",
            allow_trailing_fields=allow_trailing_fields,
        )


def test_legacy_table_parser_ignores_fortran_trailing_annotations():
    """Trailing tokens beyond the fixed read list are non-semantic."""
    table = parse_legacy_table_text("1 2 3\nCode A B\n10 1 2 204.58\n")

    assert table.rows == [["10", "1", "2"]]


def test_legacy_table_parser_rejects_header_only_tables():
    """A failed parse must not become a plausible header-only table."""
    with pytest.raises(LegacyTableParseError, match="contains no data rows"):
        parse_legacy_table_text("1 2\nCode A\n-9\n", source="rowless")


def test_table_edit_rejects_malformed_rows_before_write(tmp_path):
    """Schema edits fail before writing if the normaliser rejects the table."""
    path = tmp_path / "SUEWS_Test.txt"
    original = "1 2 3\nCode A B\n10 1\n"
    path.write_text(original, encoding="utf-8")

    with pytest.raises(LegacyTableParseError, match="expected 3 fields, got 2"):
        add_var(str(path), "C", "2", "9")

    assert path.read_text(encoding="utf-8") == original


def test_conversion_rejects_malformed_table_before_output(tmp_path):
    """Malformed source tables fail before any rowless converted file is written."""
    src = _extract_legacy_tables("2018b", tmp_path / "src")
    malformed = src / "SUEWS_Irrigation.txt"
    lines = malformed.read_text(encoding="utf-8").splitlines()
    data, marker, comment = lines[2].partition("!")
    fields = data.split()
    lines[2] = " ".join(fields[:-1]) + f" {marker}{comment}"
    malformed.write_text("\n".join(lines) + "\n", encoding="utf-8")

    out = tmp_path / "out"
    with pytest.raises(LegacyTableParseError, match="malformed data row"):
        convert_table(str(src), str(out), "2018b", "2025a", validate_profiles=False)

    assert not any(out.rglob("SUEWS_Irrigation.txt"))


def test_chained_forward_conversion_preserves_code_sets_when_table_reader_fails(
    tmp_path, monkeypatch
):
    """Regression for gh#1522: table edits must not empty legacy rows."""
    import pandas as pd  # noqa: PLC0415

    import supy.util.converter.table.table as table_mod  # noqa: PLC0415

    original_read_csv = table_mod.pd.read_csv
    edited_table_names = {
        "SUEWS_AnthropogenicHeat.txt",
        "SUEWS_Irrigation.txt",
    }

    def fail_target_table_reads(path, *args, **kwargs):
        if Path(path).name in edited_table_names:
            raise pd.errors.ParserError("simulated Windows parser failure")
        return original_read_csv(path, *args, **kwargs)

    src = _extract_legacy_tables("2018b", tmp_path / "src")
    out = tmp_path / "out"
    monkeypatch.setattr(table_mod.pd, "read_csv", fail_target_table_reads)

    convert_table(str(src), str(out), "2018b", "2025a", validate_profiles=False)

    anth_src_header, anth_src_rows = R._read_table(src / "SUEWS_AnthropogenicHeat.txt")
    anth_header, anth_rows = R._read_table(
        next(out.rglob("SUEWS_AnthropogenicEmission.txt"))
    )
    assert _codes(anth_rows) == _codes(anth_src_rows)
    assert len(anth_rows) == len(anth_src_rows)
    assert {
        "MinFCMetab",
        "MaxFCMetab",
        "FrPDDwe",
        "FcEF_v_kgkmWD",
        "FcEF_v_kgkmWE",
        "CO2PointSource",
        "BaseT_HC",
    } <= set(anth_header)
    assert "FcEF_v_kgkm" not in anth_header
    assert "BaseTHDD" not in anth_header
    assert "BaseTHDD" in anth_src_header

    _, irr_src_rows = R._read_table(src / "SUEWS_Irrigation.txt")
    irr_header, irr_rows = R._read_table(next(out.rglob("SUEWS_Irrigation.txt")))
    assert _codes(irr_rows) == _codes(irr_src_rows)
    assert len(irr_rows) == len(irr_src_rows)
    assert "H_maintain" in irr_header


@pytest.mark.parametrize("ver", _MATRIX)
def test_legacy_table_roundtrip_is_faithful(
    ver, tmp_path, legacy_tables, forward_converted
):
    """``legacy -> 2025a -> legacy`` regenerates the source tables faithfully."""
    src = legacy_tables(ver)
    fwd = forward_converted(ver)
    flat = tmp_path / "flat"
    rev = tmp_path / "rev"
    cleaned = tmp_path / "cleaned"
    for d in (flat, rev, cleaned):
        d.mkdir(parents=True, exist_ok=True)

    # Flatten the forward-converted table set.
    for produced in list(fwd.rglob("SUEWS_*.txt")) + list(fwd.rglob("*.nml")):
        shutil.copyfile(produced, flat / produced.name)

    # Capture legacy extras and regenerate the original tables.
    extras = R.capture_legacy_extras(src, ver)
    R.reverse_convert_table(flat, rev, ver, extras)

    # Cleaned baseline: source tables through the forward step-1 cleaning.
    for tbl in src.glob("SUEWS_*.txt"):
        dst = cleaned / tbl.name
        shutil.copyfile(tbl, dst)
        clean_legacy_table(str(dst))

    failures = {}
    for tbl in sorted(src.glob("SUEWS_*.txt")):
        regenerated = rev / tbl.name
        assert regenerated.exists(), f"{tbl.name} not regenerated for {ver}"
        issues = _compare_table(cleaned / tbl.name, regenerated)
        if issues:
            failures[tbl.name] = issues[:5]

    assert not failures, f"{ver} round-trip not faithful:\n" + "\n".join(
        f"  {f}: {iss}" for f, iss in failures.items()
    )


def test_runcontrol_roundtrip_preserves_keys(
    tmp_path, legacy_tables, forward_converted
):
    """RunControl.nml regenerates with identical keys and values (2018b)."""
    f90nml = pytest.importorskip("f90nml")
    ver = "2018b"
    src = legacy_tables(ver)
    fwd = forward_converted(ver)
    flat = tmp_path / "flat"
    rev = tmp_path / "rev"
    for d in (flat, rev):
        d.mkdir(parents=True, exist_ok=True)

    for produced in list(fwd.rglob("SUEWS_*.txt")) + list(fwd.rglob("*.nml")):
        shutil.copyfile(produced, flat / produced.name)
    extras = R.capture_legacy_extras(src, ver)
    R.reverse_convert_table(flat, rev, ver, extras)

    src_rc = f90nml.read(str(src / "RunControl.nml"))["runcontrol"]
    rev_rc = f90nml.read(str(rev / "RunControl.nml"))["runcontrol"]
    assert set(src_rc) == set(rev_rc), (
        f"RunControl key set differs: "
        f"src_only={set(src_rc) - set(rev_rc)} rev_only={set(rev_rc) - set(src_rc)}"
    )
    diffs = {
        k: (src_rc[k], rev_rc[k])
        for k in src_rc
        if str(src_rc[k]) != str(rev_rc[k])
    }
    assert not diffs, f"RunControl value diffs: {diffs}"


# --------------------------------------------------------------------------- #
# Full round-trip: legacy tables <-> modern YAML
# --------------------------------------------------------------------------- #
def _forward_to_yaml(tmp: Path, template: Path):
    """``legacy tables -> 2025a template -> df_state -> YAML -> df_state``.

    ``template`` is the session-cached forward conversion; the returned
    ``df_state`` has been through the YAML leg (the modern config round-trip),
    so the reverse drives off it.
    """
    df0 = load_InitialCond_grid_df(next(template.rglob("RunControl.nml")))
    cfg = SUEWSConfig.from_df_state(df0)
    # legacy provenance (C3), as suews-convert does
    cfg.strict_initial_state_bounds = False
    cfg.to_yaml(tmp / "config.yml")
    df = SUEWSConfig(
        **read_yaml((tmp / "config.yml").read_text(encoding="utf-8"))
    ).to_df_state()
    return df


def _reverse_via_writer(df, template: Path, ver: str, src: Path, tmp: Path) -> Path:
    """``df_state -> 2025a tables (writer) -> legacy tables (reverse)``."""
    written = df_state_to_tables(df, template, tmp / "Tprime")
    flat = tmp / "flat"
    flat.mkdir()
    for produced in list(written.rglob("SUEWS_*.txt")) + list(
        written.parent.rglob("*.nml")
    ):
        shutil.copyfile(produced, flat / produced.name)
    rev = tmp / "legacy_rt"
    R.reverse_convert_table(flat, rev, ver, R.capture_legacy_extras(src, ver))
    return rev


@pytest.mark.parametrize("ver", _MATRIX)
def test_full_roundtrip_legacy_yaml_legacy_is_faithful(
    ver, tmp_path, legacy_tables, forward_converted
):
    """``legacy tables -> modern YAML -> legacy tables`` regenerates the source.

    Exercises the whole loop, including the ``df_state -> 2025a tables`` writer
    that closes it. Faithfulness is asserted at the same data level as the
    table-only round-trip. ``2018b`` also covers the C3 legacy-bounds path.
    """
    src = legacy_tables(ver)
    template = forward_converted(ver)
    df = _forward_to_yaml(tmp_path, template)
    rev = _reverse_via_writer(df, template, ver, src, tmp_path)

    cleaned = tmp_path / "cleaned"
    cleaned.mkdir()
    for tbl in src.glob("SUEWS_*.txt"):
        dst = cleaned / tbl.name
        shutil.copyfile(tbl, dst)
        clean_legacy_table(str(dst))

    failures = {}
    for tbl in sorted(src.glob("SUEWS_*.txt")):
        regenerated = rev / tbl.name
        assert regenerated.exists(), f"{tbl.name} not regenerated for {ver}"
        issues = _compare_table(
            cleaned / tbl.name, regenerated, sentinel_defaults_ok=True
        )
        if issues:
            failures[tbl.name] = issues[:5]

    assert not failures, f"{ver} full round-trip not faithful:\n" + "\n".join(
        f"  {f}: {iss}" for f, iss in failures.items()
    )


def test_the_writer_leaves_the_cells_of_freed_positions(tmp_path, forward_converted):
    """What a state holds at a freed position does not reach the tables (gh#3556)."""
    template = forward_converted("2018b")
    df = _forward_to_yaml(tmp_path, template)
    odd = df.copy()
    for column in FREED_POSITIONS:
        assert column in odd.columns, column
        odd[column] = 0.123

    tables = [
        {
            path.name: path.read_text(encoding="utf-8")
            for path in df_state_to_tables(state, template, tmp_path / name).glob("*.txt")
        }
        for name, state in (("fixed", df), ("odd", odd))
    ]

    assert tables[0]
    assert tables[0] == tables[1]


def test_writer_reload_equivalence(tmp_path, forward_converted):
    """``load(df_state_to_tables(df_state)) == df_state`` (the writer contract)."""
    template = forward_converted("2016a")
    df0 = load_InitialCond_grid_df(next(template.rglob("RunControl.nml")))

    written = df_state_to_tables(df0, template, tmp_path / "Tprime")
    df1 = load_InitialCond_grid_df(next(written.parent.rglob("RunControl.nml")))

    grid = df0.index[0]
    diffs = [
        c
        for c in df0.columns
        if c in df1.columns
        and not _values_equal(str(df0.loc[grid, c]), str(df1.loc[grid, c]))
    ]
    assert not diffs, f"reload not equivalent: {len(diffs)} cols, e.g. {diffs[:6]}"


@pytest.mark.parametrize("tstep", [300, 600])
def test_pipe_capacity_keeps_its_depth_per_timestep(tmp_path, forward_converted, tstep):
    """Tables give the pipe capacity in mm per timestep, the model reads mm h-1.

    Regression for gh#3178: the loader copied the number, so with 5-minute
    steps a converted site had a twelfth of the capacity of its tables.
    """
    path_tables = tmp_path / "tables"
    shutil.copytree(forward_converted("2016a"), path_tables)
    path_runcontrol = next(path_tables.rglob("RunControl.nml"))
    nml = f90nml.read(str(path_runcontrol))
    nml["runcontrol"]["tstep"] = tstep
    nml.write(str(path_runcontrol), force=True)

    def capacity_in_tables(path):
        header, rows = R._read_table(next(path.rglob("SUEWS_SiteSelect.txt")))
        return float(rows[0][header.index("PipeCapacity")])

    df = load_InitialCond_grid_df(path_runcontrol)
    rate = df.iloc[0][("pipecapacity", "0")]
    assert rate * tstep / 3600 == pytest.approx(capacity_in_tables(path_tables))

    df[("pipecapacity", "0")] = 30.0
    written = df_state_to_tables(df, path_tables, tmp_path / "written")
    assert capacity_in_tables(written.parent) == pytest.approx(30.0 * tstep / 3600)


def test_missing_pipe_capacity_code_is_not_converted():
    """A code such as -999 reaches validation as it is, not as -11988."""
    df = pd.DataFrame([[-999.0, 300], [100.0, 300]])
    df.columns = pd.MultiIndex.from_tuples([("pipecapacity", "0"), ("tstep", "0")])
    converted = convert_pipe_capacity_unit(df)
    assert converted[("pipecapacity", "0")].tolist() == [-999.0, 1200.0]


def test_edit_propagates_through_full_roundtrip(
    tmp_path, legacy_tables, forward_converted
):
    """An edit to df_state flows through the writer + reverse into the legacy table.

    Proves the round-trip is edit-propagating, not a snapshot: change the paved
    initial albedo and confirm the regenerated legacy ``SUEWS_NonVeg`` row for
    ``Code_Paved`` carries the new value.
    """
    ver = "2016a"
    src = legacy_tables(ver)
    template = forward_converted(ver)
    df = load_InitialCond_grid_df(next(template.rglob("RunControl.nml")))
    grid = df.index[0]
    df.loc[grid, ("alb", "(0,)")] = 0.42  # paved albedo

    rev = _reverse_via_writer(df, template, ver, src, tmp_path)

    ss_header, ss_row = R._read_table(rev / "SUEWS_SiteSelect.txt")
    paved_code = ss_row[0][ss_header.index("Code_Paved")]
    nv_header, nv_rows = R._read_table(rev / "SUEWS_NonVeg.txt")
    paved_row = next(r for r in nv_rows if r[0] == paved_code)
    assert float(paved_row[nv_header.index("AlbedoMax")]) == pytest.approx(0.42)


def test_waterdist_remainder_routes_to_correct_legacy_column(
    tmp_path, forward_converted
):
    """The waterdist final-row remainder regenerates into the right legacy column.

    Regression for the reverse writer passing the list-valued column spec
    ``['ToRunoff', 'ToSoilStore']`` straight to ``set_cell(col: str)``, which
    matched no header and silently no-op'd -- losing an edited
    ``waterdist[(7, surf)]``. df_state stores a single combined remainder per
    source surface (the loader sums the two legacy columns into it); the writer
    must route it to ``ToRunoff`` for impervious source surfaces (paved) and
    ``ToSoilStore`` for pervious ones (grass), zeroing the other column.
    """
    template = forward_converted("2016a")
    df = load_InitialCond_grid_df(next(template.rglob("RunControl.nml")))
    grid = df.index[0]
    # waterdist source-surface positions: 0=paved (impervious), 4=grass (pervious).
    df.loc[grid, ("waterdist", "(7, 0)")] = 0.33
    df.loc[grid, ("waterdist", "(7, 4)")] = 0.44

    written = df_state_to_tables(df, template, tmp_path / "Tprime")
    ss_header, ss_rows = R._read_table(next(written.rglob("SUEWS_SiteSelect.txt")))
    wd_header, wd_rows = R._read_table(
        next(written.rglob("SUEWS_WithinGridWaterDist.txt"))
    )

    def _wd_row(code_col):
        code = ss_rows[0][ss_header.index(code_col)]
        return next(r for r in wd_rows if r[0] == code)

    paved = _wd_row("WithinGridPavedCode")
    grass = _wd_row("WithinGridGrassCode")
    assert float(paved[wd_header.index("ToRunoff")]) == pytest.approx(0.33)
    assert float(paved[wd_header.index("ToSoilStore")]) == pytest.approx(0.0)
    assert float(grass[wd_header.index("ToSoilStore")]) == pytest.approx(0.44)
    assert float(grass[wd_header.index("ToRunoff")]) == pytest.approx(0.0)


# --------------------------------------------------------------------------- #
# Native modern -> legacy -> modern (the cross-era benchmark direction)
# --------------------------------------------------------------------------- #
# After ``modern -> legacy -> modern`` the only df_state variables allowed to
# differ are:
# - derived/transient initial state the model recomputes on start-up;
# - the veg albedo canonicalisation (the driver re-derives ``alb(veg)`` from
#   ``albXXX_id`` each step, so the pair is one logical value);
# - era-representability: parameters the target version cannot express.
_MLM_DERIVED = {"hdd_id", "tair_av", "tmax_id", "tmin_id", "tstep_prev"}
_MLM_COMMON = _MLM_DERIVED | {
    "alb",  # veg albedo canonicalisation
    "rslmethod",
    "rsllevel",  # RunControl flags introduced after 2018b
    "soilstore_surf",  # water-surface store: not in the era nml declaration
    "use_sw_direct_albedo",  # SPARTACUS (2024a+): no legacy representation
    # SPARTACUS vertical layers (GridLayout, 2024a+): no legacy representation;
    # the reverse converter refills them from a fixed placeholder GridLayout,
    # so they round-trip only when the input happens to equal it (gh#2323).
    "height",
    "building_frac",
    "building_scale",
    "veg_frac",
    "veg_scale",
    # Their water values come from the same placeholder; the sample has used
    # its own since gh#2933.
    "soilstore_roof",
    "soilstore_wall",
    "soilstorecap_roof",
    "soilstorecap_wall",
    "statelimit_roof",
    "statelimit_wall",
    "wetthresh_roof",
    "wetthresh_wall",
}
# Pre-2018a eras: single-column WD/WE families (TrafficRate, BuildEnergyUse,
# TCritic) and no per-purpose population/traffic profiles -- heterogeneous
# modern values collapse with a warning.
_MLM_PRE2018A = {
    "popprof_24hr",
    "traffprof_24hr",
    "baset_cooling",
    "baset_heating",
    "qf0_beu",
    "trafficrate",
}
_MLM_ALLOWED = {
    # 2016a also lacks ActivityProfWD/WE (added in 2017a) so humactivity_24hr
    # cannot be represented separately.
    "2016a": _MLM_COMMON | _MLM_PRE2018A | {"pormin_dec", "humactivity_24hr"},
    "2017a": _MLM_COMMON | _MLM_PRE2018A,
    "2017b": _MLM_COMMON | _MLM_PRE2018A,
    "2018a": _MLM_COMMON,
    "2018b": _MLM_COMMON,
    "2018c": _MLM_COMMON,
    "2019a": _MLM_COMMON,
    "2019b": _MLM_COMMON,
    "2020a": _MLM_COMMON,
}

# Perturbations for the stress variant: values absent from any fixture,
# exercising every writer/carry path (direct WD/WE pairs, two-level profile
# codes with WD != WE forcing clone-on-write, OHM de-aliasing, parameter
# vectors, nml-backed initial state, cross-file moves and splits).
_MLM_PERTURB = {
    ("qf0_beu", "(0,)"): 0.7,
    ("qf0_beu", "(1,)"): 0.9,
    ("trafficrate", "(0,)"): 0.02,
    ("trafficrate", "(1,)"): 0.05,
    ("ahprof_24hr", "(3, 0)"): 0.31,
    ("ahprof_24hr", "(3, 1)"): 0.77,
    ("popprof_24hr", "(5, 0)"): 1.41,
    ("popprof_24hr", "(5, 1)"): 1.62,
    ("ohm_coef", "(0, 0, 0)"): 0.31,
    ("laipower", "(2, 1)"): 0.04,
    ("storedrainprm", "(1, 2)"): 0.6,
    ("soilstore_surf", "(3,)"): 120.0,
    ("baset_heating", "(0,)"): 13.0,
    ("baset_heating", "(1,)"): 15.0,
    ("z", "0"): 25.0,
    ("stabilitymethod", "0"): 1,
}


def _sample_df_state():
    from supy._env import trv_supy_module  # noqa: PLC0415, PLC2701

    cfg = SUEWSConfig(
        **read_yaml(
            (trv_supy_module / "sample_data" / "sample_config.yml").read_text(
                encoding="utf-8"
            )
        )
    )
    return cfg.to_df_state()


def _df_state_diff_vars(df, df2):
    """Variables whose values differ between two df_state frames (first grid).

    The freed positions are left out: a configuration has a fixed value there, and
    a table what its cell says. The other positions of the variable count.
    """
    grid = df.index[0]
    common = [c for c in df.columns if c in df2.columns and c not in FREED_POSITIONS]
    return {
        c[0]
        for c in common
        if not _values_equal(str(df.loc[grid, c]), str(df2.loc[grid, c]))
    }


def _mlm_chain(df, ver: str, tmp_path: Path, src: Path, template: Path):
    """``df_state -> <ver> legacy tables -> 2025a -> df_state``."""
    rev = _reverse_via_writer(df, template, ver, src, tmp_path)

    back = tmp_path / "T2"
    convert_table(str(rev), str(back), ver, "2025a", validate_profiles=False)
    return load_InitialCond_grid_df(next(back.rglob("RunControl.nml")))


@pytest.mark.parametrize("ver", _MATRIX)
def test_modern_to_legacy_to_modern_roundtrip(
    ver, tmp_path, legacy_tables, forward_converted
):
    """A native modern config survives ``modern -> legacy -> modern``.

    Drives the writer + reverse converter from the shipped sample config (no
    legacy original), regenerates ``ver`` tables, forward-converts them back,
    and reloads. Everything the target version can represent must round-trip;
    the allowed residual is pinned per era (derived state, the veg-albedo
    canonicalisation, era-representability losses).
    """
    df = _sample_df_state()
    df2 = _mlm_chain(df, ver, tmp_path, legacy_tables(ver), forward_converted(ver))

    unexpected = _df_state_diff_vars(df, df2) - _MLM_ALLOWED[ver]
    assert not unexpected, (
        f"{ver} modern->legacy->modern lost unexpected variables: "
        f"{sorted(unexpected)}"
    )


@pytest.mark.parametrize("ver", _MATRIX)
def test_modern_perturbed_to_legacy_roundtrip(
    ver, tmp_path, legacy_tables, forward_converted
):
    """Perturbed values survive ``modern -> legacy -> modern`` cell-for-cell.

    Stresses every writer/carry path with values present in no fixture
    (``_MLM_PERTURB``): WD/WE asymmetry forcing clone-on-write profile
    splits, distinct per-surface OHM coefficients, parameter vectors,
    nml-backed state, and the cross-file move/split carries. Each perturbed
    cell the era can represent must come back exactly.
    """
    df = _sample_df_state()
    grid = df.index[0]
    for key, value in _MLM_PERTURB.items():
        assert key in df.columns, f"perturbation key missing from df_state: {key}"
        df.loc[grid, key] = value

    df2 = _mlm_chain(df, ver, tmp_path, legacy_tables(ver), forward_converted(ver))

    unexpected = _df_state_diff_vars(df, df2) - _MLM_ALLOWED[ver]
    assert not unexpected, (
        f"{ver} perturbed modern->legacy->modern lost unexpected variables: "
        f"{sorted(unexpected)}"
    )
    lost = [
        (key, value, df2.loc[grid, key])
        for key, value in _MLM_PERTURB.items()
        if key[0] not in _MLM_ALLOWED[ver]  # representability-lost vars excluded
        and key in df2.columns
        and not _values_equal(str(value), str(df2.loc[grid, key]))
    ]
    assert not lost, f"{ver} perturbations lost through the round-trip: {lost}"


def test_cross_version_chain_2016a_modern_2018b(
    tmp_path, legacy_tables, forward_converted
):
    """Arbitrary-direction chain: ``2016a tables -> modern -> 2018b tables -> modern``.

    Loads the 2016a fixture into the modern representation, regenerates a
    *different* era's tables (2018b) from it, forward-converts those back, and
    confirms the two modern states agree on everything 2018b can represent.
    """
    df = _forward_to_yaml(tmp_path, forward_converted("2016a"))

    src_b = legacy_tables("2018b")
    template_b = forward_converted("2018b")
    tmp_b = tmp_path / "legB"
    tmp_b.mkdir()
    rev_b = _reverse_via_writer(df, template_b, "2018b", src_b, tmp_b)

    back = tmp_path / "T2B"
    convert_table(str(rev_b), str(back), "2018b", "2025a", validate_profiles=False)
    df2 = load_InitialCond_grid_df(next(back.rglob("RunControl.nml")))

    unexpected = _df_state_diff_vars(df, df2) - _MLM_ALLOWED["2018b"]
    assert not unexpected, (
        "2016a->modern->2018b->modern chain lost unexpected variables: "
        f"{sorted(unexpected)}"
    )


def test_yaml_upgrade_chain_old_schema_to_legacy(
    tmp_path, legacy_tables, forward_converted
):
    """Full arbitrary chain: old-schema YAML -> current YAML -> legacy -> modern.

    Starts from the oldest vendored release config (pre-``schema_version``),
    upgrades it through the schema-migration handlers, regenerates 2016a
    tables from it, forward-converts them back, and confirms nothing the era
    can represent is lost. This is the user-facing journey of running a
    years-old YAML against a historical table format.
    """
    from supy.util.converter.yaml_upgrade import upgrade_yaml  # noqa: PLC0415

    release_configs = _FIXTURE_ROOT.parent / "release_configs"
    old_yaml = release_configs / "2025.10.15.yml"
    if not old_yaml.exists():
        pytest.skip("release config fixture 2025.10.15.yml not vendored")

    upgraded = tmp_path / "current.yml"
    upgrade_yaml(old_yaml, upgraded, from_ver="2025.10.15")
    cfg = SUEWSConfig(**read_yaml(upgraded.read_text(encoding="utf-8")))
    df = cfg.to_df_state()

    df2 = _mlm_chain(
        df, "2016a", tmp_path, legacy_tables("2016a"), forward_converted("2016a")
    )

    # The tables carry no thermal layers, so the converter writes its own. The
    # release still gave open water the values of soil (gh#3149).
    water = [
        column
        for column in df.columns
        if column[0] in {"k_surf", "cp_surf"} and column[1].startswith("(6,")
    ]
    assert len(water) == 10
    for column in water:
        written = 0.57 if column[0] == "k_surf" else 4.188e6
        assert (df2[column] == written).all()
    df[water] = df2[water]

    unexpected = _df_state_diff_vars(df, df2) - _MLM_ALLOWED["2016a"]
    assert not unexpected, (
        "old-schema YAML -> current -> 2016a -> modern chain lost unexpected "
        f"variables: {sorted(unexpected)}"
    )


def _write_irrigation_daywat_row(
    irr_path: Path, code: str, daywat: list[float], daywatper: list[float]
) -> None:
    """Overwrite ``DayWat(1..7)`` and ``DayWatPer(1..7)`` for one row in place."""
    headers, rows = R._read_table(irr_path)
    updated = False
    for row in rows:
        if row[0] == code:
            for slot in range(1, 8):
                row[headers.index(f"DayWat({slot})")] = str(int(daywat[slot - 1]))
                row[headers.index(f"DayWatPer({slot})")] = f"{daywatper[slot - 1]:.1f}"
            updated = True
    assert updated, f"Code {code} row not found in {irr_path.name}"
    ordinals = " ".join(str(i) for i in range(1, len(headers) + 1))
    lines = [ordinals, " ".join(headers), *(" ".join(r) for r in rows), "-9", "-9"]
    irr_path.write_text("\n".join(lines) + "\n", encoding="utf-8")


def test_irrigation_weekday_slots_sunday_first_through_table_and_yaml_gh2049(
    tmp_path, forward_converted
):
    """Regression for gh#2049: ``DayWat(1..7)``/``DayWatPer(1..7)`` map Sunday-first.

    ``SUEWS_Irrigation.txt`` and ``df_state`` index ``DayWat`` and ``DayWatPer``
    Sunday-first (``1`` / ``(0,)`` = Sunday .. ``7`` / ``(6,)`` = Saturday).
    Verify that forward loading into ``WeeklyProfile`` preserves every named
    weekday and that converting back through ``to_df_state`` and
    ``df_state_to_tables`` writes the exact same Sunday-first columns.
    """
    fwd_copy = tmp_path / "fwd_2018b"
    shutil.copytree(forward_converted("2018b"), fwd_copy)

    expected_daywat = [1.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
    expected_daywatper = [0.1, 0.2, 0.3, 0.4, 0.5, 0.6, 0.7]
    sunday_first = (
        "sunday",
        "monday",
        "tuesday",
        "wednesday",
        "thursday",
        "friday",
        "saturday",
    )

    _write_irrigation_daywat_row(
        next(fwd_copy.rglob("SUEWS_Irrigation.txt")),
        "660",
        expected_daywat,
        expected_daywatper,
    )

    df = load_InitialCond_grid_df(next(fwd_copy.rglob("RunControl.nml")))
    grid = df.index[0]
    for idx in range(7):
        assert float(df.loc[grid, ("daywat", f"({idx},)")]) == pytest.approx(
            expected_daywat[idx]
        )
        assert float(df.loc[grid, ("daywatper", f"({idx},)")]) == pytest.approx(
            expected_daywatper[idx]
        )

    cfg = SUEWSConfig.from_df_state(df)
    cfg.strict_initial_state_bounds = False
    irr = cfg.sites[0].properties.irrigation
    for idx, day in enumerate(sunday_first):
        assert float(getattr(irr.daywat, day)) == pytest.approx(
            expected_daywat[idx]
        ), f"daywat.{day} mismatch"
        assert float(getattr(irr.daywatper, day)) == pytest.approx(
            expected_daywatper[idx]
        ), f"daywatper.{day} mismatch"

    df_rt = cfg.to_df_state()
    for idx in range(7):
        assert float(df_rt.loc[grid, ("daywat", f"({idx},)")]) == pytest.approx(
            expected_daywat[idx]
        )
        assert float(df_rt.loc[grid, ("daywatper", f"({idx},)")]) == pytest.approx(
            expected_daywatper[idx]
        )

    written = df_state_to_tables(df_rt, fwd_copy, tmp_path / "tables_out")
    rt_headers, rt_rows = R._read_table(next(written.rglob("SUEWS_Irrigation.txt")))
    rt_row = next(r for r in rt_rows if r[0] == "660")
    for slot in range(1, 8):
        assert float(rt_row[rt_headers.index(f"DayWat({slot})")]) == pytest.approx(
            expected_daywat[slot - 1]
        )
        assert float(rt_row[rt_headers.index(f"DayWatPer({slot})")]) == pytest.approx(
            expected_daywatper[slot - 1]
        )


def test_fractional_gdd_sdd_roundtrip_over_integer_literal_template(
    tmp_path, legacy_tables, forward_converted, caplog
):
    """Fractional gdd_id/sdd_id survive integer templates, and lossy legacy collapses warn explicitly."""
    import logging

    df = _sample_df_state()
    grid = df.index[0]
    for veg_idx in range(3):
        df.loc[grid, ("gdd_id", f"({veg_idx},)")] = 120.25
        df.loc[grid, ("sdd_id", f"({veg_idx},)")] = -239.75

    # 2016a's InitialConditionsKc1_2011.nml spells GDD_1_0=0 and GDD_2_0=-450 as integers.
    # Sample config also has non-zero gdd_base=120.0 / sdd_base=-240.0 which legacy tables cannot represent.
    with caplog.at_level(logging.WARNING, logger="SuPy"):
        df2 = _mlm_chain(
            df,
            "2016a",
            tmp_path / "uniform",
            legacy_tables("2016a"),
            forward_converted("2016a"),
        )
    for veg_idx in range(3):
        assert float(df2.loc[grid, ("gdd_id", f"({veg_idx},)")]) == pytest.approx(120.25)
        assert float(df2.loc[grid, ("sdd_id", f"({veg_idx},)")]) == pytest.approx(-239.75)
    # Non-zero gdd_base/sdd_base cannot be stored in legacy SUEWS_Veg.txt and must warn explicitly.
    assert ("gdd_base", "(0,)") not in df2.columns
    assert ("sdd_base", "(0,)") not in df2.columns
    assert any("no gdd_base/sdd_base columns" in rec.message for rec in caplog.records)
    reconstructed = SUEWSConfig.from_df_state(df2)
    dectr_lai = reconstructed.sites[0].properties.land_cover.dectr.lai
    assert float(getattr(dectr_lai.gdd_base, "value", dectr_lai.gdd_base)) == 0.0
    assert float(getattr(dectr_lai.sdd_base, "value", dectr_lai.sdd_base)) == 0.0

    # Heterogeneous per-surface gdd_id/sdd_id collapse to scalar GDD_1_0/GDD_2_0 and must warn explicitly.
    caplog.clear()
    df_het = _sample_df_state()
    for veg_idx, (gdd_val, sdd_val) in enumerate(
        ((120.25, -239.75), (80.5, -180.5), (60.75, -120.25))
    ):
        df_het.loc[grid, ("gdd_id", f"({veg_idx},)")] = gdd_val
        df_het.loc[grid, ("sdd_id", f"({veg_idx},)")] = sdd_val
        df_het.loc[grid, ("gdd_base", f"({veg_idx},)")] = 0.0
        df_het.loc[grid, ("sdd_base", f"({veg_idx},)")] = 0.0

    with caplog.at_level(logging.WARNING, logger="SuPy"):
        df_het2 = _mlm_chain(
            df_het,
            "2016a",
            tmp_path / "heterogeneous",
            legacy_tables("2016a"),
            forward_converted("2016a"),
        )
    assert any("heterogeneous per-surface gdd_id" in rec.message for rec in caplog.records)
    assert any("heterogeneous per-surface sdd_id" in rec.message for rec in caplog.records)
    assert not any("no gdd_base/sdd_base columns" in rec.message for rec in caplog.records)
    for veg_idx in range(3):
        assert float(df_het2.loc[grid, ("gdd_id", f"({veg_idx},)")]) == pytest.approx(120.25)
        assert float(df_het2.loc[grid, ("sdd_id", f"({veg_idx},)")]) == pytest.approx(-239.75)
