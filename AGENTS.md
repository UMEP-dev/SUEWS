# AGENTS.md

The core principles for work in this repository, and the index of the rules that carry it out.
`AGENTS.md` is canonical for every coding agent; `CLAUDE.md` only imports it, so edit this file and never the loader.
Setup, everyday rules and skill procedures live in the files listed under References.

## Core principles

These three principles bind everyone who works in this repository, person or agent.
Authority runs from evidence, to the decisions of named people where evidence runs out, to procedure.

1. **Intellectual honesty: evidence decides what evidence can decide.**
   Evidence is an observation, made by stated steps at a stated revision, that another party can make again or inspect in a preserved record, and that answers the question the claim asks.
   A claim of fact, including "done", gives the commit, the steps and the result.
   It is *reported* when the claimant has run it, and *confirmed* when CI, a person, or an agent that did not write the change and was given the steps but not the expected result, reproduces it; who made the claim, and who disagrees, does not matter.
   A check that repeats is repeatable, not thereby right.
   Say what was removed, skipped or failed, what is unconfirmed, what is inferred rather than observed, what was found outside the task, and what was chosen along the way.
   Object, with reasons, before acting on a plan you think is wrong.
   A fact is stated in one place; everything else points to it.
2. **Accountable authority: where evidence runs out, a named person answers.**
   When no stated steps can settle a question, or an action cannot be undone, a named person decides: the domain owner where a rule names one, otherwise a maintainer (`MAINTAINERS.md`).
   The record says who decided, when, what was known and what evidence would overturn it; it lives in the pull request or issue for a single case and in a rule for a standing decision.
   Being wrong is not a violation; a decision nobody owns, or nobody recorded, is.
   An agent decides the rest and reports each choice; an unreported choice is a defect in the change, and whoever submits the change answers for it.
3. **Bounded responsibility: finish one thing.**
   Carry a goal to a state another party can review and repeat, and stay inside it.
   What lies outside is reported, not absorbed.
   Each change is one concern, so that it can be reviewed, repeated and reverted alone.
   Work that grows beyond that is not handed over whole: a split is proposed first.

### Authority and amendment

- **Authority among instruction files**, highest first: this file; `.claude/rules/`; `.agents/skills/` and `.claude/agents/`; `dev-ref/`.
  When two disagree, follow the higher one for the task in hand and report the disagreement.
- **Where the rules are silent**, the principles guide the choice.
  They never permit what a rule reserves for a person.
- **Procedure** for the principles is in `.claude/rules/autonomous-workflow.md` ("Carrying out the core principles").
- **Principles change** only by a dedicated pull request approved by the software maintainer, who answers for them.
  An agent that believes a principle is wrong says so; it does not amend one on its own initiative.
  A typo fix that changes no meaning is exempt.

## Rule loading

Claude Code loads `.claude/rules/` automatically according to each rule's scope. Other agents must read the applicable files listed in the shared rule index below.

## References

- `MAINTAINERS.md` - Who holds each role: the maintainers, and the owners and reviewers of each module; the only file that names them
- `.claude/rules/00-project-essentials.md` - Setup, the rules that apply to all work, and what to run before committing
- `.claude/rules/` - Facts, recorded decisions, and procedure for the principles
- `.claude/README.md` - The workspace: available skills, hooks, and how rules and skills relate
- `.agents/skills/` - Skill procedures (`.claude/skills` is a compatibility symlink for Claude Code)
- `.claude/agents/` - Review subagents
- `dev-ref/REGRESSION_CHECKLIST.md` - Lessons from past failures, each with a trigger readable from the diff; read by `audit-pr` and `fix-issue`
- `.impeccable.md` - Design direction for SUEWS-facing surfaces (site/, landing, docs)
- `dev-ref/CODEBASE_AUDIT_PROTOCOL.md` - How to audit the whole repository or one subsystem at a pinned commit

## Shared rule files

Read the unscoped rules below before making changes. Read scoped rules before working on a matching path (patterns are relative to the repository root). These Markdown files are shared instructions even though they live under `.claude/`; agents without automatic rule loading must read them explicitly. Keep the rule bodies in those files so there is one maintained copy. An entry that ends with `Principle N` holds procedure for that principle.

- [.claude/rules/00-project-essentials.md](.claude/rules/00-project-essentials.md) - all work.
- [.claude/rules/autonomous-workflow.md](.claude/rules/autonomous-workflow.md) - all work; Principle 1, 2, 3.
- [.claude/rules/changelog/format.md](.claude/rules/changelog/format.md) - `CHANGELOG.md`, `changes/*.md`.
- [.claude/rules/ci/conventions.md](.claude/rules/ci/conventions.md) - `.github/workflows/**/*.yml`, `.github/workflows/**/*.yaml`, `.github/actions/**/*`, `.github/scripts/**/*`, `.github/path-filters.yml`, `.github/ci-metrics-needs.json`; Principle 1.
- [.claude/rules/code-design.md](.claude/rules/code-design.md) - all work.
- [.claude/rules/dependency-safety.md](.claude/rules/dependency-safety.md) - `pyproject.toml`, `mcp/pyproject.toml`, `scripts/security/**/*`, `.github/workflows/**/*`, `.github/actions/**/*`.
- [.claude/rules/docs/bib-topic-tags.md](.claude/rules/docs/bib-topic-tags.md) - `docs/source/assets/refs/*.bib`, `docs/source/*publications*.rst`, `docs/source/_ext/publications_topic_annotate.py`, `docs/source/_static/publications-filter.js`.
- [.claude/rules/docs/conventions.md](.claude/rules/docs/conventions.md) - `docs/**/*`, `site/**/*`, `README.md`.
- [.claude/rules/docs/release-docs-sanity.md](.claude/rules/docs/release-docs-sanity.md) - `docs/**/*`.
- [.claude/rules/fortran/conventions.md](.claude/rules/fortran/conventions.md) - `src/suews/**/*.f9*`, `src/suews/**/*.F90`, `src/suews_bridge/c_api/**/*.f9*`; Principle 1, 2.
- [.claude/rules/fortran/error-reporting.md](.claude/rules/fortran/error-reporting.md) - `src/suews/**/*.f9*`, `src/suews/**/*.F90`, `src/suews_bridge/c_api/**/*.f9*`.
- [.claude/rules/issue-description.md](.claude/rules/issue-description.md) - all work; Principle 1, 2, 3.
- [.claude/rules/labels.md](.claude/rules/labels.md) - all work.
- [.claude/rules/naming-convention.md](.claude/rules/naming-convention.md) - `src/supy/**/*.py`, `src/supy/**/*.yml`, `src/supy/**/*.yaml`, `docs/**/*`.
- [.claude/rules/physics-change-evidence.md](.claude/rules/physics-change-evidence.md) - `src/suews/src/suews_phys_*.f95`, `src/suews/ext_lib/**/*`, `test/fixtures/data_test/sample_output_2012-*.csv`, `test/fixtures/data_test/provenance.json`, `test/fixtures/data_test/stebbs_test/sample_output_stebbs.csv`, `test/fixtures/w16_most.csv`; Principle 1, 2.
- [.claude/rules/pr-description.md](.claude/rules/pr-description.md) - all work; Principle 1, 2, 3.
- [.claude/rules/python/api-approach.md](.claude/rules/python/api-approach.md) - `src/supy/**/*.py`, `docs/source/tutorials/**/*.py`.
- [.claude/rules/python/config-patterns.md](.claude/rules/python/config-patterns.md) - `src/supy/**/*.py`.
- [.claude/rules/python/conventions.md](.claude/rules/python/conventions.md) - `src/supy/**/*.py`, `mcp/**/*.py`, `scripts/**/*.py`, `.github/scripts/**/*.py`, `benchmark/**/*.py`, `docs/**/*.py`.
- [.claude/rules/python/deprecation.md](.claude/rules/python/deprecation.md) - `src/supy/**/*.py`.
- [.claude/rules/python/schema-versioning.md](.claude/rules/python/schema-versioning.md) - `src/supy/data_model/**/*`, `src/supy/util/converter/**/*`, `src/supy/sample_data/**/*`, `test/fixtures/release_configs/**/*`, `test/fixtures/sample_short/**/*`, `dev-ref/schema/schema_versioning.rst`, `docs/source/inputs/transition_guide.rst`, `.github/releases/**/*`; Principle 2.
- [.claude/rules/python/validation-rules.md](.claude/rules/python/validation-rules.md) - `src/supy/data_model/validation/**/*`, `src/supy/data_model/core/**/*.py`, `.github/ISSUE_TEMPLATE/validation-rule.md`, `test/unit/test_validator_rule_catalogue.py`, `test/unit/test_validator_rule_examples.py`, `docs/generate_rulebook_rst.py`; Principle 1, 2.
- [.claude/rules/review-convergence.md](.claude/rules/review-convergence.md) - `.agents/skills/**/*`, `.claude/agents/**/*`, `.claude/rules/**/*`, `.github/ISSUE_TEMPLATE/**/*`, `.github/PULL_REQUEST_TEMPLATE.md`, `dev-ref/**/*.md`; also read it before opening an issue or pull request, or running a review loop, outside a skill; Principle 1, 2.
- [.claude/rules/rust/bridge-contract.md](.claude/rules/rust/bridge-contract.md) - `src/suews_bridge/**`, `src/supy/_run_rust.py`, `src/supy/cmd/rust_bridge.py`, `src/supy/suews_checkpoint.py`, `src/supy/build_rust_bridge.py`, `src/suews/src/suews_type_*.f95`, `src/suews/src/suews_ctrl_type.f95`, `src/suews/src/suews_ctrl_const.f95`, `dev-ref/RUST_BRIDGE*.md`; also load when changing either side of a bridge contract; Principle 1, 2.
- [.claude/rules/rust/conventions.md](.claude/rules/rust/conventions.md) - `src/suews_bridge/**/*.rs`, `src/suews_bridge/c_api/**/*.f9*`, `src/suews_bridge/Cargo.toml`, `src/suews_bridge/Cargo.lock`, `src/suews_bridge/build.rs`.
- [.claude/rules/tests/patterns.md](.claude/rules/tests/patterns.md) - `test/**/*.py`, `benchmark/tests/**/*.py`, `.claude/scripts/test_*.py`; Principle 1, 2, 3.
- [.claude/rules/tests/verification-methodology.md](.claude/rules/tests/verification-methodology.md) - `test/**/*.py`, `benchmark/tests/**/*.py`; Principle 1.
- [.claude/rules/work-sizing.md](.claude/rules/work-sizing.md) - `.agents/skills/**/*`, `.claude/agents/**/*`, `.claude/rules/**/*`, `.github/ISSUE_TEMPLATE/**/*`, `.github/PULL_REQUEST_TEMPLATE.md`, `dev-ref/**/*.md`; also read it before opening an issue or pull request, or running a review loop, outside a skill; Principle 3.
