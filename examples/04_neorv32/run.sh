#!/usr/bin/env bash
set -euo pipefail

# Zeno example runner for the NEORV32 RISC-V SoC (fetched from upstream on first run).
# Usage: ./run.sh [ZENO_OPTIONS...]
# Examples:
#   ./run.sh                         # defaults to --backend c --trace-none --stop-time 500us
#   ./run.sh --stop-time 1ms
#   ./run.sh --backend vm --stop-time 10us

REPO_URL="https://github.com/stnolting/neorv32.git"
PINNED_SHA="a7f33432745da0aef03391d95d8e56bdbcfda1c9"

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
CACHE_ROOT="${XDG_CACHE_HOME:-$HOME/.cache}/zeno/examples"
SRC_DIR="${NEORV32_DIR:-$CACHE_ROOT/neorv32}"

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

if [ ! -f "$SRC_DIR/rtl/file_list_soc.f" ]; then
  if ! command -v git >/dev/null 2>&1; then
    echo "Error: 'git' is required to fetch NEORV32 from $REPO_URL." >&2
    exit 1
  fi
  echo "Fetching upstream NEORV32 ($PINNED_SHA) into $SRC_DIR..."
  mkdir -p "$(dirname "$SRC_DIR")"
  TMP_CLONE="$(mktemp -d "$(dirname "$SRC_DIR")/.neorv32.XXXXXX")"
  trap 'rm -rf "$TMP_CLONE"' EXIT
  git init -q "$TMP_CLONE"
  git -C "$TMP_CLONE" remote add origin "$REPO_URL"
  git -C "$TMP_CLONE" fetch --depth 1 origin "$PINNED_SHA"
  git -C "$TMP_CLONE" checkout -q FETCH_HEAD
  mv "$TMP_CLONE" "$SRC_DIR"
  trap - EXIT
fi

VHDL_FILES=()
while IFS= read -r line || [ -n "$line" ]; do
  [[ -z "$line" || "$line" =~ ^[[:space:]]*# ]] && continue
  VHDL_FILES+=("${line//\$NEORV32_HOME/$SRC_DIR}")
done < "$SRC_DIR/rtl/file_list_soc.f"

SIM_DIR="$SRC_DIR/sim"
VHDL_FILES+=(
  "$SIM_DIR/jtag_dmi_pkg.vhd"
  "$SIM_DIR/sim_uart_rx.vhd"
  "$SIM_DIR/xbus_gateway.vhd"
  "$SIM_DIR/xbus_memory.vhd"
  "$SIM_DIR/xbus_fmem.vhd"
  "$SIM_DIR/neorv32_tb.vhd"
)

HAS_BACKEND=0
HAS_TRACE=0
HAS_STOP=0
for arg in "$@"; do
  case "$arg" in
    --backend|--backend=*) HAS_BACKEND=1 ;;
    --trace-all|--trace-none|--trace-sig|--trace-sig=*|--wave|--wave=*) HAS_TRACE=1 ;;
    --stop-time|--stop-time=*) HAS_STOP=1 ;;
  esac
done

EXTRA_DEFAULTS=()
[ "$HAS_BACKEND" -eq 0 ] && EXTRA_DEFAULTS+=(--backend c)
[ "$HAS_TRACE" -eq 0 ] && EXTRA_DEFAULTS+=(--trace-none)
[ "$HAS_STOP" -eq 0 ] && EXTRA_DEFAULTS+=(--stop-time 500us)

exec $ZENO "${VHDL_FILES[@]}" --top neorv32_tb "${EXTRA_DEFAULTS[@]}" "$@"
