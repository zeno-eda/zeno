#!/bin/bash
# Runner script for Zeno VHDL test suite
ZENO_CMD="${ZENO_CMD:-cabal run --verbose=0 zeno --}"

# for env tests
export VHDL_TEST="hello world"
export TOOL_NAME="not_zeno"

for test_file in test/vhdl_suite/*.vhd; do
    echo "Running $test_file..."
    test_name=$(grep -i -E '^[[:space:]]*configuration[[:space:]]+[a-zA-Z0-9_]+' "$test_file" | head -n 1 | awk '{print $2}')
    if [ -z "$test_name" ]; then
        test_name=$(basename "$test_file" .vhd)
    fi
    $ZENO_CMD "$test_file" --top "$test_name" --trace-none --stop-time 100ns > output.log 2>&1
    EXIT_CODE=$?
    if [ $EXIT_CODE -eq 0 ] && grep -q "PASSED" output.log; then
        echo "  [PASS]"
    else
        echo "  [FAIL]"
        cat output.log
    fi
done
