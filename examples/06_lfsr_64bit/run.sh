#!/usr/bin/env bash
set -euo pipefail

# Simulate the 64-bit LFSR example (self-checking 1,000-cycle testbench)
# Usage: ./run.sh [ZENO_OPTIONS...]

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"

if [ -z "${ZENO:-}" ]; then
  if command -v zeno >/dev/null 2>&1; then
    ZENO="zeno"
  elif [ -f "$SCRIPT_DIR/../../zeno.cabal" ]; then
    ZENO="cabal run --project-dir=$SCRIPT_DIR/../.. exe:zeno --"
  else
    echo "Error: 'zeno' binary not found on PATH (set ZENO=/path/to/zeno)." >&2
    exit 1
  fi
fi

$ZENO "$SCRIPT_DIR/lfsr64.vhd" "$SCRIPT_DIR/tb_lfsr64.vhd" \
  --top tb_lfsr64 --stop-time 12us "$@"

echo "Simulation complete! Waveform written to waveform.fst"
echo "To view in GTKWave: gtkwave waveform.fst"
