#!/usr/bin/env bash
# Decide what build-publish_to_pypi.yml builds and tests, from the trigger type
# and the changed paths.
#
# Called from its determine_matrix job. Writes to GITHUB_OUTPUT:
#   buildplat            -- the platforms that build a wheel. The physics tests
#                           run in the build step, because their results depend
#                           on the binary only (gh#1300).
#   python               -- the Python a wheel is built on: the abi3 floor from
#                           pyproject's requires-python. One abi3 wheel per
#                           platform serves every later Python.
#   test_tier            -- which tests of each lane run (scripts/suews/ci_tiers.py)
#   physics_full_trigger -- why the physics lane runs in full, or "none"
#   source_lanes, source_python -- the lanes that need no wheel; Linux only
#   native_buildplat, native_python -- the lane that needs the compiled extension
#   os_compat_buildplat  -- the lane for what differs by operating system
#   abi3_smoke_buildplat, abi3_smoke_python -- the installed wheel on Pythons
#                           other than the one it was built on
#   bookend_python       -- the oldest and the newest tested Python
#
# Required environment variables:
#   EVENT_NAME           -- github.event_name
#   IS_DRAFT             -- github.event.pull_request.draft (true/false)
#   FORTRAN_CHANGED      -- detect-changes output
#   RUST_CHANGED         -- detect-changes output
#   PYTHON_CHANGED       -- detect-changes output
#   UTIL_CHANGED         -- detect-changes output
#   BUILD_CHANGED        -- detect-changes output
#   CI_CHANGED           -- detect-changes output (merge queue keeps its Linux
#                           and Windows build when CI or build tooling changed)
#   INPUT_MATRIX_CONFIG  -- inputs.matrix_config (dispatch only)
#   INPUT_PLAT_LINUX     -- inputs.plat_linux (dispatch/custom only)
#   INPUT_PLAT_MACOS_INTEL -- inputs.plat_macos_intel
#   INPUT_PLAT_MACOS_ARM -- inputs.plat_macos_arm
#   INPUT_PLAT_WINDOWS   -- inputs.plat_windows
#   INPUT_PY312..PY315   -- inputs.py312..py315
#   INPUT_TEST_TIER      -- inputs.test_tier (dispatch only)
#   INPUT_LOWEST_DIRECT_DEPS -- inputs.lowest_direct_deps (dispatch only;
#                           custom matrix requires plat_linux=true when true)
#   FULL_MATRIX          -- "true" if the PR carries the 0-ci:full-matrix label
#                           (pull_request only). Opts a PR into PR_PLATFORMS
#                           (Linux, macOS arm64, Windows); without it every PR
#                           builds and tests on Linux only. Defaults to false.
#   PHYSICS_CHANGE       -- "true" if the PR carries 0-physics:change or
#                           0-numerics:change (gh#1576). It forces the
#                           physics-full tier, so that the full -m physics suite
#                           (incl. slow) runs as a required check before merge.
#                           Defaults to false.
#   PR_PYPROJECT         -- path to the built ref's pyproject.toml (data only;
#                           the requires-python floor source of truth). The
#                           caller sparse-checks it from github.sha; defaults
#                           to ./pyproject.toml.

set -euo pipefail

# Defaults for vars that may be empty outside their event context
IS_DRAFT="${IS_DRAFT:-false}"
FULL_MATRIX="${FULL_MATRIX:-false}"
INPUT_MATRIX_CONFIG="${INPUT_MATRIX_CONFIG:-}"
INPUT_TEST_TIER="${INPUT_TEST_TIER:-all}"
INPUT_LOWEST_DIRECT_DEPS="${INPUT_LOWEST_DIRECT_DEPS:-false}"
PHYSICS_CHANGE="${PHYSICS_CHANGE:-false}"
CI_CHANGED="${CI_CHANGED:-false}"

# Platform presets
FULL_PLATFORMS='[["ubuntu-latest", "manylinux", "x86_64"], ["macos-15-intel", "macosx", "x86_64"], ["macos-15", "macosx", "arm64"], ["windows-2025", "win", "AMD64"]]'
PR_PLATFORMS='[["ubuntu-latest", "manylinux", "x86_64"], ["macos-15", "macosx", "arm64"], ["windows-2025", "win", "AMD64"]]'
MINIMAL_PLATFORMS='[["ubuntu-latest", "manylinux", "x86_64"]]'
# Merge queue: Linux runs the full queue tier; the build step on Windows runs
# only the smoke tier (the caller sets that per platform), beside the native and
# os_compat lanes; macOS is not in the queue. The nightly and tag releases keep
# the full matrix, so platform-specific defects surface there; the nightly
# tracking issue names the PRs merged since the last green night (#2241).
MERGE_QUEUE_PLATFORMS='[["ubuntu-latest", "manylinux", "x86_64"], ["windows-2025", "win", "AMD64"]]'

# FULL_PLATFORMS minus macos-15-intel, for the abi3_smoke lane of the nightly
# schedule, the "full" manual dispatch and tag releases. Those runners are scarce
# and slow: run 28990965739 (9 Jul 2026) waited ~3h54m for one while every other
# job finished within minutes, and in run 43734399764 (15 Nov 2026) two of four
# lanes hit the 45-minute job timeout there, which fails build_wheels and skips
# every job that needs it, the publish jobs included. macOS Intel wheels are
# still built and run their build-step, native and os_compat tests.
ABI3_SMOKE_PLATFORMS='[["ubuntu-latest", "manylinux", "x86_64"], ["macos-15", "macosx", "arm64"], ["windows-2025", "win", "AMD64"]]'

# Python version policy.
#
# The full candidate CPython window is authored here; its lower edge is then
# clamped to pyproject's requires-python so the build/test matrix can never
# drift from the declared support floor (gh#1553: a hardcoded cp39 build
# target collided with requires-python>=3.12 and cibuildwheel aborted with
# "No build identifiers selected"). requires-python is the single source of
# truth for the floor; this list only sets the newest tested edge.
PYTHON_CANDIDATES='["cp39", "cp310", "cp311", "cp312", "cp313", "cp314", "cp315"]'

# Resolve the floor from the built ref's pyproject (data only; the logic lives
# in this base-trusted script and its helper). PR_PYPROJECT points at a sparse
# checkout of github.sha:pyproject.toml; fall back to the repo-root copy.
PR_PYPROJECT="${PR_PYPROJECT:-pyproject.toml}"
SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
CLAMP="${SCRIPT_DIR}/clamp_python_floor.py"

# Build-side Python: the abi3 floor (lowest supported CPython). One abi3 wheel
# built there covers cp<floor>..cp3xx, since the bridge is PyO3 abi3 and
# meson-python sets limited-api=true in pyproject.toml.
BUILD_FLOOR="$(python3 "${CLAMP}" --pyproject "${PR_PYPROJECT}" --floor-tag)"
BUILD_PYTHON="[\"${BUILD_FLOOR}\"]"

# Test-side matrices: the candidate window clamped to the floor. BOOKEND is the
# floor plus the newest still-supported edge; ALL is every supported version.
BOOKEND_PYTHON="$(python3 "${CLAMP}" --pyproject "${PR_PYPROJECT}" --bookend "${PYTHON_CANDIDATES}")"
ALL_PYTHON="$(python3 "${CLAMP}" --pyproject "${PR_PYPROJECT}" --clamp "${PYTHON_CANDIDATES}")"

# Return a JSON list of CPython tags excluding the abi3 build
# floor (preserving order and deduplicating) for the installed-wheel abi3_smoke lane.
exclude_floor_python() {
  python3 -c '
import json, sys
floor = sys.argv[1]
items = json.loads(sys.argv[2])
seen = set()
out = []
for tag in items:
    if tag != floor and tag not in seen:
        seen.add(tag)
        out.append(tag)
print(json.dumps(out))
' "${BUILD_FLOOR}" "$1"
}

# Drop the Linux (manylinux) entry from a platform JSON list.
# The os_compat slice exists for behaviour that differs by operating system
# (paths, encodings, permissions, process spawning). On Linux every os_compat
# test is already selected in its primary lane (tooling, unit or native) on
# the same runner, so a Linux os_compat cell repeats about 1,100 test
# selections. It is not a pure duplicate: there the unit tests ran against the
# installed wheel, while the unit lane runs them from source. The checks that
# differ are kept against the Linux wheel in the native lane (the MCP protocol
# handshake, and `suews validate --forcing on` reaching run_ready, in process);
# what is not kept on Linux are the installed `suews` and `suews-validate`
# console-script runs in test/unit/test_validator_command_outputs.py (the unit
# lane still runs them from source; os_compat still runs them installed on
# Windows and macOS). Decision: software maintainer, 8 Dec 2026 (#2725).
drop_linux_platform() {
  python3 -c '
import json, sys
print(json.dumps([p for p in json.loads(sys.argv[1]) if p[1] != "manylinux"]))
' "$1"
}

# The compiled extension might change
NEEDS_MULTIPLATFORM=false
if [[ "${FORTRAN_CHANGED}" == "true" ]] || [[ "${RUST_CHANGED}" == "true" ]] || [[ "${BUILD_CHANGED}" == "true" ]]; then
  NEEDS_MULTIPLATFORM=true
fi

# The Pythons the installed wheel is tried on, before the build Python is taken
# out: the bookends for PRs, none for the merge queue, all for nightly, tag and
# full dispatch.
SMOKE_PYTHON="$BOOKEND_PYTHON"
PHYSICS_FULL_TRIGGER=none

# Pull requests build and test on Linux only. The 0-ci:full-matrix label opts a
# PR into PR_PLATFORMS (Linux, macOS arm64, Windows) whatever it changes; use it
# for build-system, Fortran I/O and path-handling changes. The tier logic below
# does not depend on the label.
PR_MATRIX_PLATFORMS="$MINIMAL_PLATFORMS"
PR_MATRIX_NOTE="Linux only (add 0-ci:full-matrix for every PR platform)"
if [[ "${FULL_MATRIX}" == "true" ]]; then
  PR_MATRIX_PLATFORMS="$PR_PLATFORMS"
  PR_MATRIX_NOTE="0-ci:full-matrix label - reduced platforms"
fi

if [[ "${EVENT_NAME}" == "pull_request" ]]; then
  # The full physics suite (incl. slow) runs on four automatic triggers (#2349),
  # with no exemption for drafts. Two are here: fortran/rust/build changes, and
  # the 0-physics:change and 0-numerics:change labels. Any other PR runs
  # physics-core: the smoke tests and the exact sample-output test.
  PR_KIND="Ready PR"
  if [[ "${IS_DRAFT}" == "true" ]]; then
    PR_KIND="Draft PR"
  fi
  if [[ "$NEEDS_MULTIPLATFORM" == "true" ]]; then
    TIER=physics-full
    PHYSICS_FULL_TRIGGER=compiled_or_build_change
    echo "${PR_KIND} with fortran/rust/build changes - ${PR_MATRIX_NOTE}, full physics (physics-full)"
  else
    TIER=physics-core
    echo "${PR_KIND} without fortran/rust/build changes - ${PR_MATRIX_NOTE}, physics-core"
  fi
  echo "buildplat=$PR_MATRIX_PLATFORMS" >> "$GITHUB_OUTPUT"
  NATIVE_BUILDPLAT="$PR_MATRIX_PLATFORMS"
  ABI3_SMOKE_BUILDPLAT="$PR_MATRIX_PLATFORMS"
  OS_COMPAT_BUILDPLAT="$PR_MATRIX_PLATFORMS"
  # gh#1576: a physics- or numerics-change PR runs the full physics tier (incl. slow)
  # so an output shift surfaces here rather than in the nightly.
  if [[ "${PHYSICS_CHANGE}" == "true" ]]; then
    echo "Physics/numerics-change PR (0-physics:change or 0-numerics:change) - forcing full physics tier (incl. slow)"
    TIER=physics-full
    PHYSICS_FULL_TRIGGER=classification_label
  fi
  echo "python=$BUILD_PYTHON" >> "$GITHUB_OUTPUT"
  echo "test_tier=$TIER" >> "$GITHUB_OUTPUT"

elif [[ "${EVENT_NAME}" == "merge_group" ]]; then
  # The merge queue is the third automatic trigger of the full physics suite
  # (#2349); the nightly is the fourth. The label only changes the reason given,
  # and widens the platforms as a code change does.
  MERGE_TIER=physics-full
  MERGE_PLATFORMS="$MERGE_QUEUE_PLATFORMS"
  PHYSICS_FULL_TRIGGER=merge_group
  if [[ "${PHYSICS_CHANGE}" == "true" ]]; then
    echo "Merge queue validation - physics/numerics-change PR, full physics tier (incl. slow)"
    PHYSICS_FULL_TRIGGER=classification_label
  elif [[ "$NEEDS_MULTIPLATFORM" == "true" ]] || [[ "${CI_CHANGED}" == "true" ]] || \
       [[ "${PYTHON_CHANGED}" == "true" ]] || [[ "${UTIL_CHANGED}" == "true" ]]; then
    echo "Merge queue validation - full physics on Linux, smoke tests in the Windows wheel build"
  else
    # Only tests (or other non-package files) changed across the queued group, so
    # every wheel is byte-for-byte what master already validated. One Linux build
    # is enough to run the new tests; the nightly still covers them on every
    # platform.
    echo "Merge queue validation - tests-only change, Linux only, full physics"
    MERGE_PLATFORMS="$MINIMAL_PLATFORMS"
  fi
  echo "buildplat=$MERGE_PLATFORMS" >> "$GITHUB_OUTPUT"
  echo "python=$BUILD_PYTHON" >> "$GITHUB_OUTPUT"
  echo "test_tier=$MERGE_TIER" >> "$GITHUB_OUTPUT"
  # The PR's own CI has tried the installed wheel on the newest Python. The
  # queue's job is to validate the combined tree, so it runs no abi3_smoke lane.
  SMOKE_PYTHON="$BUILD_PYTHON"
  NATIVE_BUILDPLAT="$MERGE_PLATFORMS"
  ABI3_SMOKE_BUILDPLAT="[]"
  OS_COMPAT_BUILDPLAT="$MERGE_PLATFORMS"

elif [[ "${EVENT_NAME}" == "schedule" ]]; then
  echo "Nightly - full matrix, all tests (abi3_smoke skips macos-15-intel; see ABI3_SMOKE_PLATFORMS)"
  echo "buildplat=$FULL_PLATFORMS" >> "$GITHUB_OUTPUT"
  echo "python=$BUILD_PYTHON" >> "$GITHUB_OUTPUT"
  echo "test_tier=all" >> "$GITHUB_OUTPUT"
  SMOKE_PYTHON="$ALL_PYTHON"
  NATIVE_BUILDPLAT="$FULL_PLATFORMS"
  ABI3_SMOKE_BUILDPLAT="$ABI3_SMOKE_PLATFORMS"
  OS_COMPAT_BUILDPLAT="$FULL_PLATFORMS"
  PHYSICS_FULL_TRIGGER=schedule

elif [[ "${EVENT_NAME}" == "workflow_dispatch" ]]; then
  case "${INPUT_TEST_TIER}" in
    smoke|core|cfg|physics-core|standard|physics-full|all)
      ;;
    *)
      echo "::error::determine-matrix: invalid INPUT_TEST_TIER='${INPUT_TEST_TIER}' (expected smoke|core|cfg|physics-core|standard|physics-full|all)" >&2
      exit 1
      ;;
  esac
  case "${INPUT_MATRIX_CONFIG}" in
    full)
      echo "Manual dispatch: full matrix"
      echo "buildplat=$FULL_PLATFORMS" >> "$GITHUB_OUTPUT"
      echo "python=$BUILD_PYTHON" >> "$GITHUB_OUTPUT"
      SMOKE_PYTHON="$ALL_PYTHON"
      NATIVE_BUILDPLAT="$FULL_PLATFORMS"
      ABI3_SMOKE_BUILDPLAT="$ABI3_SMOKE_PLATFORMS"
      OS_COMPAT_BUILDPLAT="$FULL_PLATFORMS"
      ;;
    pr)
      echo "Manual dispatch: PR-style reduced matrix"
      echo "buildplat=$PR_PLATFORMS" >> "$GITHUB_OUTPUT"
      echo "python=$BUILD_PYTHON" >> "$GITHUB_OUTPUT"
      NATIVE_BUILDPLAT="$PR_PLATFORMS"
      ABI3_SMOKE_BUILDPLAT="$PR_PLATFORMS"
      OS_COMPAT_BUILDPLAT="$PR_PLATFORMS"
      ;;
    minimal)
      echo "Manual dispatch: minimal matrix"
      echo "buildplat=$MINIMAL_PLATFORMS" >> "$GITHUB_OUTPUT"
      echo "python=$BUILD_PYTHON" >> "$GITHUB_OUTPUT"
      NATIVE_BUILDPLAT="$MINIMAL_PLATFORMS"
      ABI3_SMOKE_BUILDPLAT="$MINIMAL_PLATFORMS"
      OS_COMPAT_BUILDPLAT="$MINIMAL_PLATFORMS"
      ;;
    custom)
      echo "Manual dispatch: custom platform matrix"
      echo "  Build is always cp312-abi3; py3X toggles select the Pythons of the abi3_smoke lane"

      PLATFORMS="["
      [[ "${INPUT_PLAT_LINUX}" == "true" ]] && PLATFORMS+='["ubuntu-latest", "manylinux", "x86_64"],'
      [[ "${INPUT_PLAT_MACOS_INTEL}" == "true" ]] && PLATFORMS+='["macos-15-intel", "macosx", "x86_64"],'
      [[ "${INPUT_PLAT_MACOS_ARM}" == "true" ]] && PLATFORMS+='["macos-15", "macosx", "arm64"],'
      [[ "${INPUT_PLAT_WINDOWS}" == "true" ]] && PLATFORMS+='["windows-2025", "win", "AMD64"],'
      PLATFORMS="${PLATFORMS%,}]"

      if [[ "$PLATFORMS" == "[]" ]]; then
        echo "::error::Custom matrix requires at least one platform"
        exit 1
      fi

      if [[ "${INPUT_LOWEST_DIRECT_DEPS}" == "true" ]] && [[ "${INPUT_PLAT_LINUX:-false}" != "true" ]]; then
        echo "::error::Custom matrix with lowest_direct_deps=true requires plat_linux=true (lowest-direct dependency smoke tests run on the Linux cp312 wheel)"
        exit 1
      fi

      # Build py3X test matrix from dispatch toggles
      TEST_PYS="["
      [[ "${INPUT_PY312:-false}" == "true" ]] && TEST_PYS+='"cp312",'
      [[ "${INPUT_PY313:-false}" == "true" ]] && TEST_PYS+='"cp313",'
      [[ "${INPUT_PY314:-false}" == "true" ]] && TEST_PYS+='"cp314",'
      [[ "${INPUT_PY315:-false}" == "true" ]] && TEST_PYS+='"cp315",'
      TEST_PYS="${TEST_PYS%,}]"

      if [[ "$TEST_PYS" == "[]" ]]; then
        echo "::error::Custom matrix requires at least one Python version"
        exit 1
      fi

      echo "buildplat=$PLATFORMS" >> "$GITHUB_OUTPUT"
      echo "python=$BUILD_PYTHON" >> "$GITHUB_OUTPUT"
      SMOKE_PYTHON="$TEST_PYS"
      NATIVE_BUILDPLAT="$PLATFORMS"
      ABI3_SMOKE_BUILDPLAT="$PLATFORMS"
      OS_COMPAT_BUILDPLAT="$PLATFORMS"
      ;;
    *)
      echo "::error::determine-matrix: invalid INPUT_MATRIX_CONFIG='${INPUT_MATRIX_CONFIG}' (expected full|pr|minimal|custom)" >&2
      exit 1
      ;;
  esac
  echo "test_tier=${INPUT_TEST_TIER}" >> "$GITHUB_OUTPUT"
  if [[ "${INPUT_TEST_TIER}" == "physics-full" ]] || [[ "${INPUT_TEST_TIER}" == "all" ]]; then
    PHYSICS_FULL_TRIGGER=workflow_dispatch
  fi

else
  # Tag pushes - full build matrix for releases.
  echo "Tag release - full matrix, all tests (abi3_smoke skips macos-15-intel; see ABI3_SMOKE_PLATFORMS)"
  echo "buildplat=$FULL_PLATFORMS" >> "$GITHUB_OUTPUT"
  echo "python=$BUILD_PYTHON" >> "$GITHUB_OUTPUT"
  echo "test_tier=all" >> "$GITHUB_OUTPUT"
  SMOKE_PYTHON="$ALL_PYTHON"
  NATIVE_BUILDPLAT="$FULL_PLATFORMS"
  ABI3_SMOKE_BUILDPLAT="$ABI3_SMOKE_PLATFORMS"
  OS_COMPAT_BUILDPLAT="$FULL_PLATFORMS"
  PHYSICS_FULL_TRIGGER=tag_release
fi

# The two CPython bookends (floor and newest after the requires-python clamp),
# independent of the trigger. The nightly tolerance-spread job runs on exactly
# these two so its artefacts stay comparable night to night.
echo "bookend_python=$BOOKEND_PYTHON" >> "$GITHUB_OUTPUT"

echo 'source_lanes=["tooling","unit"]' >> "$GITHUB_OUTPUT"
echo "source_python=$BUILD_PYTHON" >> "$GITHUB_OUTPUT"
echo "native_python=$BUILD_PYTHON" >> "$GITHUB_OUTPUT"
echo "native_buildplat=$NATIVE_BUILDPLAT" >> "$GITHUB_OUTPUT"
# The wheel's own Python is tested by the other lanes. With no other Python left
# there is no abi3_smoke lane, so its platform list is empty too.
ABI3_SMOKE_PYTHON="$(exclude_floor_python "${SMOKE_PYTHON}")"
if [[ "${ABI3_SMOKE_PYTHON}" == "[]" ]]; then
  ABI3_SMOKE_BUILDPLAT="[]"
fi
echo "abi3_smoke_python=$ABI3_SMOKE_PYTHON" >> "$GITHUB_OUTPUT"
echo "abi3_smoke_buildplat=$ABI3_SMOKE_BUILDPLAT" >> "$GITHUB_OUTPUT"
OS_COMPAT_BUILDPLAT="$(drop_linux_platform "${OS_COMPAT_BUILDPLAT}")"
echo "os_compat_buildplat=$OS_COMPAT_BUILDPLAT" >> "$GITHUB_OUTPUT"
echo "physics_full_trigger=$PHYSICS_FULL_TRIGGER" >> "$GITHUB_OUTPUT"
