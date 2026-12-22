# Recorded test debt

`known_defects.yml` links existing ledger records to the primary contract in
`contracts.yml`, a fixing or disposition issue, and a classification.
The ledgers retain the test behaviour; the mapping adds ownership and reporting.

Run `python scripts/lint/check_test_debt.py --strict --json test-debt.json` to
check the inventory and print Markdown, or use `--report` to report findings
without failing the command.
The checker uses only the standard library and PyYAML and never imports test or
model code.

A selector requires a ledger ID and may restrict exact `id`, `file`, `function`,
`group`, `category` or `owner_issue` values, or a literal `id_prefix`.
All attributes are conjunctive; there are no regular expressions or fallback
mappings.
Each extracted record must match exactly one selector, and each selector must
match at least one record.
An existing native owner must agree with the mapping.
Issue references are positive integers or strings of the form `#123`.
When the last entry in a selector disappears, remove its mapping too.

The registered sources are:

| Ledger | Source | Record unit |
| --- | --- | --- |
| R | `scripts/lint/rust_optional_reads_baseline.json` | Function/reader counter; reads reported as occurrences |
| U | `scripts/lint/fortran_uninit_baseline.json` | Compiler diagnostic |
| L | `scripts/lint/fortran_literals_baseline.json` | File/kind counter; literals reported as occurrences |
| S | `test/unit/schema_contract_baseline.json` | Classified field, pending rule or warning swallow |
| M | `test/unit/known_mutation_gaps.json` | Mutation record; anchor/mutation slices reported separately |
| J1, J2, J3 | `src/suews_bridge/tests/yaml_jacobian.rs` | Dead key, clobbered layer or non-unit delta pair |
| J0-multi, J0-nan | Same Rust file | Reviewed multi-owner or non-finite slot (currently empty) |
| O | `scripts/suews/gen_capi_field_observer.py` | Excluded component |
| N | `scripts/lint/fortran_snan_expected_failures.json` | Expected failing JUnit node |
| X1 | `test/physics/test_option_sweep.py` | `OPTION_VALUES_XFAIL` entry |
| X | Python files under `test/` and `benchmark/` | Other xfail source site, identified by file, scope and ordinal |
| rust-ignore | Rust files under `src/suews_bridge/` | Ignore attribute, including conditional ignore (currently empty) |
| T1, T2 | `test/unit/test_legacy_table_roundtrip.py` | Sentinel column or version/variable pair |
| Z | `scripts/lint/check_saved_fortran_locals.py` | Allowed file/local pair (currently empty) |

Counts describe stored records, not unique underlying bugs: several records and
ledgers can refer to the same fault.
Occurrence weights are meaningful only within their own counter ledgers.
`defect`, `coverage_gap` and `accepted_exception` are reported separately.
Pending documentation rules use `coverage_gap`; active mutation failures and
unwired parameters use `defect`.
Legacy docstring ignores in `.ruff.toml` are outside this test-defect inventory.
Environment-dependent skips are not exhaustively inventoried.
The Rust reader supports literal string/pair arrays and fails on unsupported
syntax; it is not a full Rust parser.
The Python reader evaluates literals, other constants of the same file and set
unions.
It refuses a constant that the file writes to more than once, so that every
entry stands in the definition.
Writes are assignments to the constant or one of its items, and calls of the
usual methods that change it.
A change made another way is not noticed: under another name, from another file,
through what a call returns, or by a later import or function of the same name.
The suppression scan finds `xfail` and `unittest.expectedFailure`, however they
are imported, and Rust ignore attributes.
It does not resolve names built at run time, such as with `getattr`, a marker
given as a string, such as `add_marker("xfail")`, or Rust macros.

The closing rule is detection only, as decided by Ting Sun on 21 November 2026.
The separate `Recorded test debt` workflow splits owner auditing into two
categories on pull requests and daily on the default branch:

- **Active owners** (`active_issues` in the JSON report): any issue referenced
  by at least one `defect` or `coverage_gap` record (including issues that also
  own `accepted_exception` records). Each active owner must exist in this
  repository as an issue (not a pull request or redirect) and remain `open`.
- **Rationale owners** (`rationale_issues` in the JSON report): issues whose
  records are exclusively `accepted_exception`. Each rationale owner records a
  historical disposition decision; it must exist in this repository as an issue
  (not a pull request or redirect), and may be `closed`.

`issues` in the JSON report remains the sorted union of `active_issues` and
`rationale_issues`.
Closed active owners, as well as missing, pull-request, redirected, transferred,
or unverifiable owners of either kind, fail that workflow and appear in its job
summary; a server error is retried three times first.
It has read permissions only, does not reopen issues, and is not connected to
an existing required check.
A `pull_request` run executes the PR's own workflow definition, so its owner
check is advisory for the PR, as every CI check is.
The trusted audit is the scheduled run on the default branch, and the token
only reads issues.
A successful audit says `green with N recorded defects`; this describes inventory
and ownership checks, not the scientific validity of the model.
Issue state is time-dependent and is not checked by offline pytest.
