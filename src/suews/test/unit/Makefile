# SUEWS Fortran unit tests -- see README.md in this directory.
#
# Usage (from the repository root):   make test-fortran
#        (from src/suews):            make test-fortran
#        (from this directory):       make run
#
# The kernel subset the tests exercise is recompiled, with runtime checks on,
# into build/fortran-unit-tests at the repository root (BUILD_DIR below). That
# directory sits outside src/suews, so the library's cleanup (`make -C src/suews
# clean`, which deletes every *.o and *.mod under src/suews) and the stale-object
# invalidation `make dev` runs when its build configuration changes can never
# reach it; `make dev` itself writes only build/cpXY. Nothing is read from the
# library's objects, `mod/` or `lib/` either, so neither build can change the
# other.

# Paths
UNIT_DIR := $(patsubst %/,%,$(dir $(abspath $(lastword $(MAKEFILE_LIST)))))
REPO_ROOT := $(abspath $(UNIT_DIR)/../../../..)
KERNEL_DIR := $(UNIT_DIR)/../../src
BUILD_DIR := $(REPO_ROOT)/build/fortran-unit-tests
OBJ_DIR := $(BUILD_DIR)/obj
MOD_DIR := $(BUILD_DIR)/mod
BIN_DIR := $(BUILD_DIR)/bin

# Compilers. GNU make's built-in FC default is f77, so only honour FC when it
# was set on the command line or in the environment.
ifeq ($(origin FC),default)
FC := gfortran
endif
ifeq ($(origin CC),default)
CC := gcc
endif

# Runtime-check flags shared by the kernel subset and the tests.
#   -fcheck=all            bounds, pointer, array-temporary and recursion checks
#   -finit-real=snan       poison uninitialised REAL locals with signalling NaN
#   -finit-integer=-999999 poison uninitialised INTEGER locals
#   -finit-derived         extend that poisoning to derived-type components
#                          that have no default initialiser; without it the
#                          state-initialisation tests could pass on memory that
#                          merely happened to be zero
CHECKFLAGS := -O0 -g -fbacktrace -fcheck=all \
	-finit-real=snan -finit-integer=-999999 -finit-derived

# Kernel subset: the warning set of the shipped build (Makefile.gfortran), so
# the long-standing kernel warnings do not bury the test output.
KERNEL_FFLAGS := -cpp -ffree-line-length-none -frecursive \
	-Wall -Wno-unused-label -Wno-unused-dummy-argument -Wno-unused-variable \
	$(CHECKFLAGS) -J$(MOD_DIR)

# Test sources: the full -Wall -Wextra set.
TEST_FFLAGS := -cpp -ffree-line-length-none -frecursive -Wall -Wextra \
	$(CHECKFLAGS) -I$(MOD_DIR) -J$(MOD_DIR)

CFLAGS_C := -O0 -g -Wall

# Configuration stamp: the compilers and flags that reach the compile lines.
# It is rewritten only when its content changes, so running with a different
# FC, CC or flag set rebuilds everything, and an unchanged rerun rebuilds
# nothing.
CONFIG_STAMP := $(BUILD_DIR)/config.stamp
CONFIG_TEXT := FC=$(FC) | CC=$(CC) | KERNEL_FFLAGS=$(KERNEL_FFLAGS) | TEST_FFLAGS=$(TEST_FFLAGS) | CFLAGS_C=$(CFLAGS_C)

# Kernel sources the tests depend on, in module-dependency order (the order of
# UTILS and PHYS in ../../Makefile). Each object is chained to the one before
# it, so the order also holds under `make -j`.
KERNEL_SRC := \
	suews_ctrl_const \
	suews_type_stebbs \
	suews_type_surface \
	suews_type_vegetation \
	suews_type_anthro \
	suews_type_waterdist \
	suews_type_snow \
	suews_type_spartacus \
	suews_type_ehc \
	suews_type_heat \
	suews_type_hydro \
	suews_type_atmosphere \
	suews_type_soil \
	suews_type_landcover \
	suews_ctrl_type \
	suews_ctrl_error \
	suews_util_meteo \
	suews_util_datetime \
	suews_util_time \
	suews_phys_atmmoiststab \
	suews_phys_lumps \
	suews_phys_dyohm \
	suews_phys_ohm \
	suews_phys_rslprof \
	suews_phys_stebbs

KERNEL_OBJS := $(OBJ_DIR)/suews_ctrl_error_tls.o \
	$(addprefix $(OBJ_DIR)/,$(addsuffix .o,$(KERNEL_SRC)))

FRAMEWORK_OBJ := $(OBJ_DIR)/test_framework.o

# Test programs that must pass.
TESTS := test_state_init test_atmmoiststab test_lumps test_ohm test_dyohm test_rslprof test_stebbs
# Self-test of the harness: it asserts things that are false on purpose and
# must therefore exit non-zero, with exactly SELFTEST_FAILURES failures.
SELFTEST := test_selftest_failures
SELFTEST_FAILURES := 3

TEST_BINS := $(addprefix $(BIN_DIR)/,$(TESTS) $(SELFTEST))

.PHONY: all build run clean FORCE
all: run

build: $(TEST_BINS)

$(OBJ_DIR) $(MOD_DIR) $(BIN_DIR):
	mkdir -p $@

$(CONFIG_STAMP): FORCE | $(OBJ_DIR)
	@if [ ! -f $@ ] || [ "$$(cat $@)" != '$(CONFIG_TEXT)' ]; then \
		printf '%s\n' '$(CONFIG_TEXT)' > $@; \
		echo "[OK] build configuration recorded in $@; rebuilding"; \
	fi

FORCE:

$(OBJ_DIR)/suews_ctrl_error_tls.o: $(KERNEL_DIR)/suews_ctrl_error_tls.c $(UNIT_DIR)/Makefile $(CONFIG_STAMP) | $(OBJ_DIR)
	$(CC) $(CFLAGS_C) -c $< -o $@

# One explicit rule per kernel object; each depends on its predecessor.
define kernel_rule
$(OBJ_DIR)/$(1).o: $(KERNEL_DIR)/$(1).f95 $(2) $(UNIT_DIR)/Makefile $(CONFIG_STAMP) | $(OBJ_DIR) $(MOD_DIR)
	$(FC) $(KERNEL_FFLAGS) -c $$< -o $$@
endef
KERNEL_PREV := $(OBJ_DIR)/suews_ctrl_error_tls.o
$(foreach src,$(KERNEL_SRC),$(eval $(call kernel_rule,$(src),$(KERNEL_PREV)))$(eval KERNEL_PREV := $(OBJ_DIR)/$(src).o))

$(FRAMEWORK_OBJ): $(UNIT_DIR)/test_framework.f95 $(UNIT_DIR)/Makefile $(CONFIG_STAMP) | $(OBJ_DIR) $(MOD_DIR)
	$(FC) $(TEST_FFLAGS) -c $< -o $@

# Each test program links the framework and the whole kernel subset.
$(BIN_DIR)/%: $(UNIT_DIR)/%.f95 $(FRAMEWORK_OBJ) $(KERNEL_OBJS) $(UNIT_DIR)/Makefile $(CONFIG_STAMP) | $(BIN_DIR)
	$(FC) $(TEST_FFLAGS) $< $(FRAMEWORK_OBJ) $(KERNEL_OBJS) -o $@

# Run every test program, then the harness self-test. Exit non-zero if any
# test failed or crashed, if a test reported no SUMMARY line, or if the
# self-test did not fail in exactly the expected way.
run: build
	@n_fail=0; n_pass_total=0; n_fail_total=0; \
	for t in $(TESTS); do \
		out=$$($(BIN_DIR)/$$t 2>&1); rc=$$?; \
		printf '%s\n' "$$out"; \
		summary=$$(printf '%s\n' "$$out" | grep '^SUMMARY '); \
		p=$$(printf '%s\n' "$$summary" | sed -n 's/.* passed=\([0-9]*\).*/\1/p'); \
		f=$$(printf '%s\n' "$$summary" | sed -n 's/.* failed=\([0-9]*\).*/\1/p'); \
		if [ $$rc -ne 0 ] || [ -z "$$p" ]; then \
			echo "[X] $$t exited with status $$rc"; n_fail=$$((n_fail + 1)); \
		fi; \
		n_pass_total=$$((n_pass_total + $${p:-0})); n_fail_total=$$((n_fail_total + $${f:-0})); \
	done; \
	out=$$($(BIN_DIR)/$(SELFTEST) 2>&1); rc=$$?; \
	f=$$(printf '%s\n' "$$out" | sed -n 's/^SUMMARY .* failed=\([0-9]*\).*/\1/p'); \
	if [ $$rc -ne 0 ] && [ "$$f" = "$(SELFTEST_FAILURES)" ]; then \
		echo "[OK] harness self-test failed as expected (exit $$rc, $$f deliberate failures)"; \
	else \
		printf '%s\n' "$$out"; \
		echo "[X] harness self-test: expected non-zero exit with $(SELFTEST_FAILURES) failures, got exit $$rc and '$$f'"; \
		n_fail=$$((n_fail + 1)); \
	fi; \
	echo "============================================================"; \
	echo "Fortran unit tests: $$n_pass_total assertions passed, $$n_fail_total failed, $$n_fail program(s) failed"; \
	echo "============================================================"; \
	if [ $$n_fail -ne 0 ]; then exit 1; fi

clean:
	rm -rf $(BUILD_DIR)
