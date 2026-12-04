# SUEWS Simplified Makefile - Essential recipes only
.PHONY: help setup submodules dev docs-setup reinstall test test-smoke test-all test-fortran audit-deps docs livehtml contracts-site clean format bridge plugin agent-plugin

# Default Python
PYTHON := python

help:
	@echo "SUEWS Development - Essential Commands"
	@echo ""
	@echo "  setup      - Create virtual environment (if using uv)"
	@echo "  dev        - Build and install in editable mode"
	@echo "  docs-setup - Install documentation dependencies and strip legacy .pth hooks"
	@echo "  test       - Everyday dev tests (core/data_model/physics/io, no slow)"
	@echo "  test-smoke - Run smoke tests only (fast CI validation, ~30-60 sec)"
	@echo "  test-all   - Run ALL tests including slow and peripheral surfaces"
	@echo "  test-fortran - Fortran unit tests (gfortran only; no Python build needed)"
	@echo "  audit-deps - Audit Python dependencies and startup hooks"
	@echo "  docs       - Build documentation"
	@echo "  contracts-site - Build and validate versioned forcing/output contracts site"
	@echo "  clean      - Smart clean (keeps .venv if active)"
	@echo "  bridge     - Build the Rust engine CLI with its run command (needs the physics library: make dev)"
	@echo "  format     - Format Python and Fortran code"
	@echo ""
	@echo "Quick start:"
	@echo "  With uv:    make setup && source .venv/bin/activate && make dev"
	@echo ""
	@echo "Common workflows:"
	@echo "  Fresh start:     make clean && make dev"
	@echo "  Update code:     git pull && make dev"
	@echo "  Test changes:    make dev && make test"
	@echo "  CI validation:   make test-smoke"

# Setup virtual environment (for uv users)
setup:
	@if command -v uv >/dev/null 2>&1; then \
		if [ ! -d ".venv" ]; then \
			echo "Creating uv virtual environment..."; \
			uv venv; \
			echo "Created .venv"; \
			echo "-> Now run: source .venv/bin/activate"; \
		else \
			echo "Virtual environment already exists at .venv"; \
		fi \
	else \
		echo "uv not found. Install with: brew install uv"; \
		echo "Or use conda/mamba instead"; \
		exit 1; \
	fi

# Initialise git submodules (idempotent - safe to run multiple times)
submodules:
	@git submodule update --init --recursive

# Build and install in editable mode
dev:
	@# Check for activated virtual environment
	@if [ -z "$$VIRTUAL_ENV" ]; then \
		echo ""; \
		echo "ERROR: No virtual environment activated."; \
		echo ""; \
		echo "Please activate a virtual environment first:"; \
		echo "  make setup && source .venv/bin/activate && make dev"; \
		echo ""; \
		echo "Or with conda:"; \
		echo "  mamba activate suews-dev && make dev"; \
		echo ""; \
		exit 1; \
	fi
	@$(MAKE) submodules
	@echo "Installing SUEWS in editable mode..."
	@# Get current Python version tag
	@PYVER=$$($(PYTHON) -c "import sys; print(f'cp{sys.version_info.major}{sys.version_info.minor}')") || { \
		echo "ERROR: Failed to get Python version"; \
		exit 1; \
	}; \
	echo "Python version: $$PYVER"; \
	# Stale build detection: check for builds from different Python versions \
	if [ -d "build" ]; then \
		STALE_BUILDS=$$(ls -d build/cp* 2>/dev/null | grep -v "build/$$PYVER" || true); \
		if [ -n "$$STALE_BUILDS" ]; then \
			echo ""; \
			echo "WARNING: Found build directories for different Python versions:"; \
			echo "$$STALE_BUILDS"; \
			echo ""; \
			echo "Cleaning stale builds to avoid import errors..."; \
			for dir in $$STALE_BUILDS; do \
				rm -rf "$$dir"; \
				echo "  Removed: $$dir"; \
			done; \
			echo ""; \
		fi \
	fi; \
	# Uninstall first if build directory is missing (post-clean state); otherwise \
	# invalidate stale Meson stamps if build env (e.g. SUEWS_INIT_REAL or \
	# SUEWS_BUILD_PROFILE) changed since the last build. \
	if [ ! -d "build/$$PYVER" ]; then \
		echo "Build directory missing for $$PYVER - performing clean reinstall..."; \
		if command -v uv >/dev/null 2>&1; then \
			uv pip uninstall supy 2>/dev/null || true; \
		else \
			$(PYTHON) -m pip uninstall supy -y 2>/dev/null || true; \
		fi \
	else \
		$(PYTHON) src/supy/run_make.py --sync-builddir src/suews "build/$$PYVER"; \
	fi
	@# Install build dependencies first (required for --no-build-isolation).
	@# setuptools builds sdist-only dependencies, e.g. numexpr (via atmosp) on CPython 3.15.
	@if command -v uv >/dev/null 2>&1; then \
		echo "Using uv for fast installation..."; \
		uv pip install wheel setuptools pytest "numpy>=2.0" "meson-python>=0.12.0"; \
		if [ -x "/opt/homebrew/bin/gfortran" ]; then \
			echo "Using Homebrew gfortran for macOS compatibility"; \
			bash -c 'PATH="$$HOME/.cargo/bin:$$PATH" FC=/opt/homebrew/bin/gfortran uv pip install --no-build-isolation -e ".[dev]"'; \
		else \
			uv pip install --no-build-isolation -e ".[dev]"; \
		fi \
	else \
		$(PYTHON) -m pip install wheel setuptools pytest "numpy>=2.0" "meson-python>=0.12.0"; \
		if [ -x "/opt/homebrew/bin/gfortran" ]; then \
			FC=/opt/homebrew/bin/gfortran $(PYTHON) -m pip install --no-build-isolation -e ".[dev]"; \
		else \
			$(PYTHON) -m pip install --no-build-isolation -e ".[dev]"; \
		fi \
	fi
	@# Ensure meson build directory is initialized (fixes post-clean state)
	@$(MAKE) rebuild-meson
	@echo "Build complete"

# Install docs-only dependencies without re-installing the package
docs-setup:
	@# Check for activated virtual environment
	@if [ -z "$$VIRTUAL_ENV" ]; then \
		echo ""; \
		echo "ERROR: No virtual environment activated."; \
		echo ""; \
		echo "Please activate a virtual environment first:"; \
		echo "  make setup && source .venv/bin/activate && make dev && make docs-setup"; \
		echo ""; \
		exit 1; \
	fi
	@$(PYTHON) -c "import sys; sys.exit(sys.version_info < (3, 12))" || { \
		echo "ERROR: SUEWS requires Python 3.12 or newer (requires-python in pyproject.toml)."; \
		exit 1; \
	}
	@TMP_REQ=$$(mktemp "$${TMPDIR:-/tmp}/suews-docs.XXXXXX" 2>/dev/null || mktemp -t suews-docs); \
	trap 'rm -f "$$TMP_REQ"' EXIT; \
	$(PYTHON) scripts/security/export_pyproject_requirements.py --extra docs > "$$TMP_REQ"; \
	if command -v uv >/dev/null 2>&1; then \
		echo "Installing documentation dependencies with uv..."; \
		uv pip install -r "$$TMP_REQ"; \
	else \
		echo "Installing documentation dependencies with pip..."; \
		$(PYTHON) -m pip install -r "$$TMP_REQ"; \
	fi; \
	$(PYTHON) scripts/security/remove_legacy_namespace_pth.py

# Deprecated: use 'make clean && make dev' instead (kept for backwards compatibility)
reinstall:
	@echo "Note: 'make reinstall' is deprecated. Use 'make clean && make dev' instead."
	@echo "Forcing clean reinstall..."
	@rm -rf build
	@$(MAKE) dev

# Initialize meson build after clean OR rebuild if sources changed
rebuild-meson:
	@# Get Python version for build directory naming
	@PYVER=$$($(PYTHON) -c "import sys; print(f'cp{sys.version_info.major}{sys.version_info.minor}')") || { \
		echo "ERROR: Failed to get Python version. Is Python available?"; \
		exit 1; \
	}; \
	if [ -z "$$PYVER" ]; then \
		echo "ERROR: Could not determine Python version"; \
		exit 1; \
	fi; \
	if [ ! -d "build/$$PYVER" ]; then \
		echo "Initializing meson build directory for $$PYVER..."; \
		mkdir -p "build/$$PYVER"; \
		if cd "build/$$PYVER" && meson setup ../.. --prefix=$$VIRTUAL_ENV; then \
			echo "[OK] Build directory initialized"; \
		else \
			echo "ERROR: meson setup failed"; \
			exit 1; \
		fi; \
	else \
		echo "Rebuilding changed Fortran sources..."; \
		$(PYTHON) src/supy/run_make.py --sync-builddir src/suews "build/$$PYVER"; \
		BRIDGE_SO=$$(ls build/$$PYVER/src/supy/suews_bridge.* 2>/dev/null | head -1); \
		if [ -n "$$BRIDGE_SO" ] && [ -d "src/suews_bridge/src" ]; then \
			STALE=$$(find src/suews_bridge/src src/suews_bridge/c_api \
				src/suews_bridge/build.rs src/suews_bridge/Cargo.toml \
				-newer "$$BRIDGE_SO" 2>/dev/null | head -1); \
			if [ -n "$$STALE" ]; then \
				echo "Rust bridge sources changed - forcing rebuild..."; \
				rm -f build/$$PYVER/src/supy/suews_bridge.* build/$$PYVER/src/supy/bin/suews*; \
			fi; \
		fi; \
		if cd "build/$$PYVER" && ninja; then \
			echo "[OK] Fortran extension rebuilt"; \
		else \
			echo "ERROR: ninja build failed"; \
			exit 1; \
		fi; \
	fi

# Run tests - Four local entry points available:
# - test-smoke: Fast critical tests (~30-60 sec) - used in CI wheel validation
# - test: Everyday development tests (model, data model, physics, I/O;
#         excludes slow and the peripheral surfaces below)
# - test-all: All tests including slow - comprehensive validation
# - test-qgis: UMEP/QGIS compatibility tests (Windows + Python 3.12 target)
#
# The everyday `test` selection deliberately leaves out peripheral surfaces
# (test/cmd, test/mcp, test/docs, test/knowledge, test/umep). When you touch
# one of those, run its directory directly (`pytest test/cmd`) or `make
# test-all`. CI selects by markers and is unaffected by this default.
TEST_DEFAULT_PATHS := test/test_api_surface.py test/core test/data_model test/physics test/io_tests
TEST_WAVE3_DEFAULT_PATHS := test/tooling test/unit test/native test/physics test/e2e
# Worker cap for the everyday run. pytest-xdist distributes the selection
# across up to TEST_JOBS processes with work stealing, the same scheduler CI
# uses; the measured local wall time drops from about 10 minutes serial to
# about 2 minutes. The cap exists because every worker that draws one of the
# full-year DailyState tests materialises its own year of output (about 1 GB);
# raise it on a machine with memory to spare: make test TEST_JOBS=8
TEST_JOBS ?= 4
test: lint-fortran-constants lint-python-constants
	@echo "Running everyday development tests (core, data model, physics, I/O)..."
	@echo "NOTE: slow regressions and peripheral surfaces (cmd, mcp, docs,"
	@echo "      knowledge, umep) are excluded - run 'make test-all' or the"
	@echo "      relevant directory (e.g. 'pytest test/cmd') when touched."
	@echo "      Runs on up to $(TEST_JOBS) workers (make test TEST_JOBS=N);"
	@echo "      re-run only the last failures with 'pytest --lf'."
	@echo ""
	@if find test/unit test/native test/tooling test/e2e -type f \( -name 'test_*.py' -o -name '*_test.py' \) 2>/dev/null | grep -q .; then \
		TEST_PATHS="$(TEST_WAVE3_DEFAULT_PATHS)"; \
	elif find test/core test/data_model test/io_tests -type f \( -name 'test_*.py' -o -name '*_test.py' \) 2>/dev/null | grep -q .; then \
		TEST_PATHS="$(TEST_DEFAULT_PATHS)"; \
	else \
		TEST_PATHS="$(TEST_DEFAULT_PATHS)"; \
	fi; \
	$(PYTHON) -m pytest $$TEST_PATHS -m "not slow and not qgis" -n auto --maxprocesses=$(TEST_JOBS) --dist worksteal -v --tb=short --durations=10

# Smoke tests - fast critical path tests for CI
test-smoke:
	@echo "Running smoke tests (critical path only)..."
	@echo "This is the fastest test tier for CI wheel validation."
	@echo ""
	$(PYTHON) -m pytest test -m "smoke and not (medium or slow) and not qgis" -v --tb=short --durations=10

# All tests including slow tests
test-all:
	@echo "Running ALL tests including slow tests and peripheral surfaces..."
	@echo ""
	$(PYTHON) -m pytest test -v --tb=short --durations=10

# Fortran unit tests (gh#505): compile a runtime-checked copy of the kernel
# subset under test and run the pure-Fortran suites in src/suews/test/unit.
# Needs only gfortran and gcc; independent of `make dev`.
test-fortran:
	$(MAKE) -C src/suews test-fortran

# UMEP/QGIS compatibility tests
test-qgis:
	@echo "Running UMEP/QGIS compatibility tests..."
	@echo "Target runtime is Windows + Python 3.12 (current QGIS 3 LTR / QGIS 4)."
	@echo "Other platforms/interpreters collect these tests as skipped."
	@echo ""
	@QGIS_PATH=$$(if find test/native/umep -type f \( -name 'test_*.py' -o -name '*_test.py' \) 2>/dev/null | grep -q .; then echo test/native/umep; elif find test/umep -type f \( -name 'test_*.py' -o -name '*_test.py' \) 2>/dev/null | grep -q .; then echo test/umep; else echo test; fi); \
	$(PYTHON) -m pytest "$$QGIS_PATH" -m "qgis and native" -v --tb=short --durations=10

# Audit installed dependency hooks and declared dependency advisories
audit-deps:
	@TMP_REQ=$$(mktemp "$${TMPDIR:-/tmp}/suews-audit.XXXXXX" 2>/dev/null || mktemp -t suews-audit); \
	TMP_AUDIT_ENV=$$(mktemp -d "$${TMPDIR:-/tmp}/suews-audit-env.XXXXXX" 2>/dev/null || mktemp -d -t suews-audit-env); \
	trap 'rm -f "$$TMP_REQ"; rm -rf "$$TMP_AUDIT_ENV"' EXIT; \
	$(PYTHON) scripts/security/export_pyproject_requirements.py --extra dev --extra docs > "$$TMP_REQ"; \
	echo "Auditing Python startup hooks in the active environment..."; \
	$(PYTHON) scripts/security/audit_python_startup.py; \
	echo ""; \
	echo "Auditing declared dependencies against PyPI advisories..."; \
	if command -v uv >/dev/null 2>&1; then \
		uv venv "$$TMP_AUDIT_ENV"; \
		uv pip install --python "$$TMP_AUDIT_ENV/bin/python" -r "$$TMP_REQ" pip-audit; \
		"$$TMP_AUDIT_ENV/bin/python" scripts/security/remove_legacy_namespace_pth.py; \
		"$$TMP_AUDIT_ENV/bin/python" -m pip_audit; \
	elif $(PYTHON) -c "import pip_audit" >/dev/null 2>&1; then \
		$(PYTHON) scripts/security/remove_legacy_namespace_pth.py --dry-run; \
		$(PYTHON) -m pip_audit -r "$$TMP_REQ"; \
	else \
		echo "ERROR: pip-audit is required. Install uv or run: $(PYTHON) -m pip install pip-audit"; \
		exit 1; \
	fi

# Build documentation
docs:
	$(MAKE) -C docs html

livehtml:
	$(MAKE) -C docs livehtml

# Build and validate static forcing/output data-contract artefacts (matches CI)
CONTRACTS_SITE_DIR ?= build/contracts-site/contracts
CONTRACTS_BASE_URL ?= https://suews.io
CONTRACTS_PRESERVE_FROM ?=
contracts-site:
	@echo "Building and validating forcing and output contract artefacts..."
	$(PYTHON) scripts/suews/publish_contracts.py \
		--output-dir "$(CONTRACTS_SITE_DIR)" \
		--base-url "$(CONTRACTS_BASE_URL)" \
		$(if $(CONTRACTS_PRESERVE_FROM),--preserve-from "$(CONTRACTS_PRESERVE_FROM)",)

# Smart clean - preserves .venv if you're in it
clean:
	@echo "Cleaning build artifacts..."
	@rm -rf build dist *.egg-info .pytest_cache
	@find . -name "*.pyc" -delete
	@find . -name "__pycache__" -type d -exec rm -rf {} +
	@$(MAKE) -C src/suews clean 2>/dev/null || true
	@$(MAKE) -C docs clean 2>/dev/null || true
	@if [ -n "$$VIRTUAL_ENV" ] && [ -d ".venv" ]; then \
		echo "[OK] Cleaned (keeping .venv - you're using it)"; \
		echo "-> Run 'make dev' to rebuild"; \
	elif [ -d ".venv" ]; then \
		echo "Removing .venv (not active)..."; \
		rm -rf .venv; \
		echo "[OK] Cleaned everything including .venv"; \
	else \
		echo "[OK] Cleaned"; \
	fi

# Build the Rust bridge CLI binary
bridge:
	@if ! command -v cargo >/dev/null 2>&1; then \
		echo "ERROR: cargo not found. Install Rust: https://rustup.rs"; \
		exit 1; \
	fi
	@echo "Building Rust bridge CLI..."
	cd src/suews_bridge && cargo build --release --features physics,arrow-output
	@echo "Binary at: src/suews_bridge/target/release/suews-engine"
	@echo "Run: src/suews_bridge/target/release/suews-engine --help"

# Format code
format:
	ruff format src test
	@# fprettify finds .fprettify.rc by searching the parent directories of each file
	fprettify src/suews/src/*.f95 || true

# Regenerate the distributable plugin bundle (plugins/suews/skills/) from the
# single source of truth (.agents/skills/). Run after editing a skill; the
# parity test in test/mcp/test_packaging_manifests.py guards against drift.
plugin:
	$(PYTHON) scripts/build_plugin.py

# Generate the standalone SUEWS agent marketplace repository. Override
# AGENT_PLUGIN_OUT to point at an existing checkout of UMEP-dev/suews-agent.
AGENT_PLUGIN_OUT ?= ../suews-agent
agent-plugin:
	$(PYTHON) scripts/build_agent_plugin.py --output $(AGENT_PLUGIN_OUT)

# Linux-only real-physics witness; execute on remote compute or CI, not macOS.
.PHONY: test-rss-growth test-rss-growth-contract
RSS_GROWTH_ARGS ?= --output rss-growth
test-rss-growth:
	$(PYTHON) scripts/suews/rss_growth.py $(RSS_GROWTH_ARGS)

test-rss-growth-contract:
	@RSS_TEST=$$(if [ -f test/core/test_rss_growth.py ]; then echo test/core/test_rss_growth.py; elif [ -f test/tooling/test_rss_growth.py ]; then echo test/tooling/test_rss_growth.py; else echo test/core/test_rss_growth.py; fi); \
	$(PYTHON) -m pytest "$$RSS_TEST" -q

.PHONY: lint-fortran-constants lint-python-constants
lint-fortran-constants:
	$(PYTHON) scripts/lint/check_fortran_literals.py

lint-python-constants:
	$(PYTHON) scripts/lint/check_python_literals.py
