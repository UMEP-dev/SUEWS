#!/usr/bin/env bash
# Decide whether a pull request or merge-queue run may merge (gh#2094).
#
# The pr-gate job of build-publish_to_pypi.yml runs this with the result of
# every job it waits for and what detect-changes and determine_matrix said.
# Exits 0 when each job that was needed succeeded, 1 otherwise. A variable that
# is not set, a result that is missing and an answer that is neither true nor
# false block.

set -euo pipefail

MAY_MERGE=true
refuse() {
  echo "[X] $1"
  MAY_MERGE=false
}

# check NAME RESULT NEEDED -- a job that was needed must have succeeded; one
# that was not may have been skipped instead.
check() {
  local name="$1" result="$2" needed="$3"
  if [[ "${result}" == "success" ]] && [[ "${needed}" =~ ^(true|false)$ ]]; then
    echo "[OK] ${name}: success"
  elif [[ "${result}" == "skipped" ]] && [[ "${needed}" == "false" ]]; then
    echo "[OK] ${name}: skipped, not needed"
  else
    refuse "${name}: '${result}', needed: '${needed}'"
  fi
}

echo "event: ${EVENT_NAME}"
echo "needs-build: ${NEEDS_BUILD}"
echo "physics or numerics label: ${PHYSICS_CHANGE}"
echo "test tier: ${TEST_TIER}"
echo ""

if [[ "${DETECT_CHANGES_RESULT}" != "success" ]]; then
  echo "[X] detect-changes: '${DETECT_CHANGES_RESULT}', so what had to run is unknown"
  exit 1
fi
if ! [[ "${EVENT_NAME}" =~ ^(pull_request|merge_group)$ ]]; then
  refuse "event '${EVENT_NAME}': only a pull request or the merge queue may merge"
fi
if ! [[ "${PHYSICS_CHANGE}" =~ ^(true|false)$ ]]; then
  refuse "label for physics or numerics: '${PHYSICS_CHANGE}'"
fi

# These run every time.
check "check_test_markers" "${CHECK_MARKERS_RESULT}" "true"
check "check_physics_label" "${PHYSICS_LABEL_RESULT}" "true"
check "schema_version_audit" "${SCHEMA_AUDIT_RESULT}" "true"
check "data_interface_audit" "${DATA_INTERFACE_AUDIT_RESULT}" "true"

# These run when their own paths changed (gh#2095, gh#2096).
check "rust_test" "${RUST_TEST_RESULT}" "${RUST_TEST_CHANGED}"
check "rust_clippy" "${RUST_CLIPPY_RESULT}" "${RUST_CLIPPY_CHANGED}"
check "encoding_audit" "${ENCODING_AUDIT_RESULT}" "${ENCODING_AUDIT_CHANGED}"
check "workflow_security" "${WORKFLOW_SECURITY_RESULT}" "${WORKFLOW_SECURITY_CHANGED}"
check "dependency_audit" "${DEPENDENCY_AUDIT_RESULT}" "${DEPENDENCY_AUDIT_CHANGED}"
check "fortran_uninit" "${FORTRAN_UNINIT_RESULT}" "${FORTRAN_UNINIT_CHANGED}"
check "rust_capi_observer" "${RUST_CAPI_OBSERVER_RESULT}" "${RUST_CAPI_OBSERVER_CHANGED}"

# These run when code changed.
check "build_mcp" "${BUILD_MCP_RESULT}" "${NEEDS_BUILD}"
check "tooling" "${TOOLING_RESULT}" "${NEEDS_BUILD}"
check "unit" "${UNIT_RESULT}" "${NEEDS_BUILD}"

# The wheel and the tests that use it are needed for a physics or numerics label
# as well. native, physics, os_compat and abi3_smoke run inside build_wheels, so
# their result is that job's.
WHEEL_NEEDED=true
if [[ "${NEEDS_BUILD}" == "false" ]] && [[ "${PHYSICS_CHANGE}" == "false" ]]; then
  WHEEL_NEEDED=false
fi
check "build_wheels" "${BUILD_WHEELS_RESULT}" "${WHEEL_NEEDED}"
check "native" "${NATIVE_RESULT}" "${WHEEL_NEEDED}"
check "physics" "${PHYSICS_RESULT}" "${WHEEL_NEEDED}"

# Every platform built, apart from Linux, needs an os_compat cell. One that the
# matrix lost would otherwise pass on the result of build_wheels (gh#2728).
if python3 -c '
import json, sys
built, cells = (json.loads(text or "[]") for text in sys.argv[1:])
sys.exit(cells != [platform for platform in built if platform[1] != "manylinux"])
' "${BUILT_PLATFORMS}" "${OS_COMPAT_BUILDPLAT}"; then
  check "os_compat on ${OS_COMPAT_BUILDPLAT:-[]}" "${OS_COMPAT_RESULT}" "${WHEEL_NEEDED}"
else
  refuse "os_compat: planned for ${OS_COMPAT_BUILDPLAT:-[]}, but the platforms built are ${BUILT_PLATFORMS:-[]}"
fi

# The merge queue tries the wheel on no other Python, and there is none when
# requires-python is the newest CPython.
ABI3_SMOKE_NEEDED="${WHEEL_NEEDED}"
if [[ "${ABI3_SMOKE_PYTHON}" == "[]" ]]; then
  ABI3_SMOKE_NEEDED=false
fi
check "abi3_smoke on ${ABI3_SMOKE_PYTHON}" "${ABI3_SMOKE_RESULT}" "${ABI3_SMOKE_NEEDED}"
check "lowest_direct_deps" "${LOWEST_DIRECT_DEPS_RESULT}" "${LOWEST_DIRECT_DEPS_REQUIRED}"

# A wheel job that succeeded must have run every core test. Only a pull request
# without a physics or numerics label may leave the slow physics tests out.
CORE_GUARD_NEEDED=false
if [[ "${BUILD_WHEELS_RESULT}" == "success" ]]; then
  CORE_GUARD_NEEDED=true
  SMALLEST_TIER=physics-full
  if [[ "${EVENT_NAME}" == "pull_request" ]] && [[ "${PHYSICS_CHANGE}" == "false" ]]; then
    SMALLEST_TIER=physics-core
  fi
  if [[ "${TEST_TIER}" != "physics-full" ]] && [[ "${TEST_TIER}" != "${SMALLEST_TIER}" ]]; then
    refuse "test tier '${TEST_TIER}': this run needs ${SMALLEST_TIER}"
  fi
fi
check "core_guard" "${CORE_GUARD_RESULT}" "${CORE_GUARD_NEEDED}"

echo ""
if [[ "${MAY_MERGE}" != "true" ]]; then
  echo "[X] This run may not merge"
  exit 1
fi
echo "[OK] Every job that was needed succeeded"
