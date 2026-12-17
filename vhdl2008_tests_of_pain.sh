#!/usr/bin/env bash
# ==============================================================================
# vhdl2008_tests_of_pain.sh
#
# Clones the VHDL-2008 grammar and semantic test suite (if needed), builds Zeno,
# executes the full test suite against Zeno, and generates reports.
# ==============================================================================

set -e

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
REPO_URL="https://github.com/aaazcy/vhdl2008-grammar-test-suite.git"
SUITE_DIR="${SCRIPT_DIR}/vhdl2008-grammar-test-suite"

echo "============================================================"
echo "          Zeno: VHDL-2008 Tests of Pain Runner              "
echo "============================================================"

# 1. Clone repository if not present
if [ ! -d "${SUITE_DIR}" ]; then
    echo "[1/3] Cloning VHDL-2008 Grammar Test Suite..."
    git clone "${REPO_URL}" "${SUITE_DIR}"
else
    echo "[1/3] VHDL-2008 Grammar Test Suite directory found: ${SUITE_DIR}"
fi

# 2. Build Zeno
echo "[2/3] Building Zeno with cabal..."
cd "${SCRIPT_DIR}"
cabal build --verbose=0 exe:zeno

# 3. Run the test suite
echo "[3/3] Running tests against Zeno..."
python3 "${SCRIPT_DIR}/scripts/run_vhdl2008_suite.py" --suite-dir "${SUITE_DIR}" "$@"

EXIT_CODE=$?

# Update backlog report if running full suite (no filter arguments)
if [ $# -eq 0 ]; then
    echo "Updating test failures backlog..."
    python3 "${SCRIPT_DIR}/scripts/generate_backlog.py"
fi

echo "============================================================"
echo " Done! Reports generated:"
echo "   - Markdown Report : vhdl2008_test_results.md"
echo "   - Failures CSV    : vhdl2008_failures.csv"
if [ $# -eq 0 ]; then
    echo "   - Backlog Report  : test_failures_backlog.md"
fi
echo "============================================================"
exit $EXIT_CODE
