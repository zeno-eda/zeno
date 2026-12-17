#!/usr/bin/env bash
# Profiling runner script for Zeno simulation on NeoRV32
set -e

DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
cd "$DIR"

STOP_TIME="${1:-10us}"

echo "=== Building Zeno with GHC Cost-Centre Profiling ==="
cabal build exe:zeno --enable-profiling --ghc-options="-fprof-auto-top -rtsopts"

if [ -z "${ZENO_BIN:-}" ]; then
    ZENO_BIN=$(cabal list-bin exe:zeno --enable-profiling --ghc-options="-fprof-auto-top -rtsopts" 2>/dev/null | tail -n 1 || true)
fi
if [ -z "${ZENO_BIN:-}" ] || [ ! -x "$ZENO_BIN" ]; then
    ZENO_BIN=$(find "$DIR/dist-newstyle" -type f \( -name zeno -o -name zeno.exe \) -perm -u+x -printf '%T@ %p\n' 2>/dev/null | sort -nr | head -n 1 | cut -d' ' -f2-)
fi
if [ -z "${ZENO_BIN:-}" ] || [ ! -x "$ZENO_BIN" ]; then
    ZENO_BIN=$(command -v zeno 2>/dev/null || true)
fi
if [ -z "${ZENO_BIN:-}" ] || [ ! -x "$ZENO_BIN" ]; then
    echo "Error: could not locate executable 'zeno' binary" >&2
    exit 1
fi

echo "=== Running NEORV32 Simulation with RTS Profiling (stop-time: $STOP_TIME) ==="
cd "$DIR/neorv32/sim"
ZENO="$ZENO_BIN" \
ZENO_RTS_ARGS="+RTS -M4G -p -s -RTS" \
./zeno.sh --stop-time "$STOP_TIME" --trace-none

echo "=== Profiling Run Complete ==="
if [ -f zeno.prof ]; then
    echo "Top 30 Cost Centres by Time:"
    head -n 45 zeno.prof
fi
