# SUEWS Developer Documentation

This directory contains internal documentation, architectural rationale, and audit ledgers for SUEWS core developers and coding agents.

## Authority

These guides are the lowest authority among the repository's instruction files.
The order is stated in [`AGENTS.md`](../AGENTS.md) ("Authority and amendment") and nowhere else;
when a guide here disagrees with a rule, skill or agent file, follow the higher one and report the disagreement.

## Quick Navigation

### Getting Started
- **[Onboarding Guide](onboarding-guide.md)** - Comprehensive guide for new developers
  - Environment setup, workflow overview, first contribution checklist
  - Start here if you are new to the team

- **[Building Locally](building-locally.md)** - Quick guide to build and test SUEWS from source
  - Prerequisites (`gfortran`, Rust toolchain, `meson`, `ninja`, `uv`, Python `>= 3.12`), setup, build profiles, and test commands

### Development Workflows / Quality & Auditing
- **[CODEBASE_AUDIT_PROTOCOL.md](CODEBASE_AUDIT_PROTOCOL.md)** - Canonical protocol for whole-repository and subsystem audits
  - Evidence standards, verification methodology, and subsystem audit tracking

- **[Coding Guidelines](CODING_GUIDELINES.md)** - Code style and conventions overview
  - Python, Fortran, and Rust bridge standards
  - Naming conventions, logging, and formatting

- **[Fortran Naming Conventions](FORTRAN_NAMING_CONVENTIONS.md)** - Fortran naming standards and migration notes
  - File (`suews_<category>_<name>.f95`), module (`module_<category>_<name>`), and derived-type (`dts_<name>`) patterns
  - Migration strategy from legacy code

- **[Feature Development Workflow](FEATURE_DEVELOPMENT_WORKFLOW.md)** - Managing large features with incremental PRs
  - Breaking down features into reviewable chunks
  - Stacked and parallel PR strategies
  - Git worktrees for parallel development

- **[Merge Queue](MERGE_QUEUE.md)** - GitHub merge queue best practices
  - Adding PRs to the queue (`/queue-pr`, `gh pr merge --auto`) and monitoring status
  - CI matrix behaviour and troubleshooting queue failures

- **[Review Process](REVIEW_PROCESS.md)** - Pull request review procedures
  - Code governance, `0-physics:change` / `0-numerics:change` gates, and review workflow
  - Manual maintainer routing for governance and process changes

- **[Regression Checklist](REGRESSION_CHECKLIST.md)** - Lessons from past failures, each with a trigger readable from the diff
  - Read by the `audit-pr` and `fix-issue` skills from the base branch

- **[exercise-docs pilots](exercise-docs-pilots/)** - Summaries of `exercise-docs` pilot runs on hand-written pages
  - [Getting Started](exercise-docs-pilots/getting-started.md): known-answer comparison and water-balance check (#2167)
  - [Transition Guide](exercise-docs-pilots/20261130-transition-guide-pilot.md): negative-control check and unsigned-YAML finding (#2164)

- **[Maintainers](../MAINTAINERS.md)** - Who holds each role
  - The maintainers, and the owners and reviewers of each module

- **[Rust Bridge Design](RUST_BRIDGE_DESIGN.md)** - Responsibilities, data flow, and shared audit rules
- **[Rust Bridge Baseline Audit](RUST_BRIDGE_AUDIT.md)** - Checked boundaries, known deviations, and follow-up evidence

- **[Adding a Parameter at the Rust Level](RUST_BRIDGE_ADD_PARAMETER.md)** - Bringing a new parameter through the Rust bridge
  - The eight hand-maintained steps, from the Fortran type to the YAML reader and data model
  - Where a mistake fails silently, and a checklist

- **[ESTM Reactivation](ESTM_REACTIVATION.md)** - Bringing back the disabled ESTM storage-heat scheme
  - What gh#1802 took out of the build and where it lives in git history
  - The blockers to fix first, then the mechanical restore

### Testing
- **[Testing Guidelines](testing/TESTING_GUIDELINES.md)** - Overall testing strategy
  - Composed pytest markers, CI test tiers, and `importlib.resources` package-data access
  - FIRST principles and AAA pattern

- **[Fortran Test Patterns](testing/FORTRAN_TEST_PATTERNS.md)** - Historical Fortran unit-testing exploration (unimplemented; `f90wrap` removed)
  - Retained as historical context; active physics tests run via `SUEWSSimulation` and `suews_bridge`

- **[Error Handling](testing/ERROR_HANDLING_PATTERNS.md)** - Historical error-UX design exploration (unimplemented)
  - Retained as historical context; active error handling follows `.claude/rules/fortran/error-reporting.md` and `.claude/rules/rust/conventions.md`

### Operations
- **[Issue Triage](ISSUE_TRIAGE.md)** - How to manage GitHub issues
  - Four-tier (`1-*`..`4-*`) and `0-*` automation labels
  - Assignment and triage workflow

- **[Release Manual](RELEASE_MANUAL.md)** - Release procedures
  - CalVer (`YYYY.M.D`) single-wheel PyPI releases and TestPyPI `.dev` builds
  - GitHub Pages release docs archives (`release-docs-archive.yml` + `pages-deploy.yml`) and Zenodo DOI archiving

## External Links
- [GitHub Repository](https://github.com/UMEP-dev/SUEWS)
- [User Documentation](https://docs.suews.io)
- [GitHub Issues](https://github.com/UMEP-dev/SUEWS/issues)
- [SUEWS Community Forum (Discourse)](https://community.suews.io)

## Note for AI Assistants
Shared coding-agent instructions start in [AGENTS.md](../AGENTS.md), with active rules, skills, and review subagents maintained under `.claude/`.
