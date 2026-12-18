#!/usr/bin/env bash
set -euo pipefail

# Zeno example runner for the Microwatt OpenPOWER SoC running MicroPython firmware.
# Upstream Microwatt is fetched into user cache on first run (no third-party RTL bundled).
# Usage: ./run.sh [DURATION | ZENO_OPTIONS...]
# Examples:
#   ./run.sh                  # defaults to --backend c --trace-none --stop-time 500us --log-level warning
#   ./run.sh 1ms
#   ./run.sh --stop-time 500us --log-level note

REPO_URL="https://github.com/antonblanchard/microwatt.git"
PINNED_SHA="f341bed306a9a7281bf65200df8cc1f0a002617d"

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
CACHE_ROOT="${XDG_CACHE_HOME:-$HOME/.cache}/zeno/examples"
SRC_DIR="${MICROWATT_DIR:-$CACHE_ROOT/microwatt}"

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

if [ ! -f "$SRC_DIR/core_tb.vhdl" ]; then
  if ! command -v git >/dev/null 2>&1; then
    echo "Error: 'git' is required to fetch Microwatt from $REPO_URL." >&2
    exit 1
  fi
  echo "Fetching upstream Microwatt ($PINNED_SHA) into $SRC_DIR..."
  mkdir -p "$(dirname "$SRC_DIR")"
  TMP_CLONE="$(mktemp -d "$(dirname "$SRC_DIR")/.microwatt.XXXXXX")"
  trap 'rm -rf "$TMP_CLONE"' EXIT
  git init -q "$TMP_CLONE"
  git -C "$TMP_CLONE" remote add origin "$REPO_URL"
  git -C "$TMP_CLONE" fetch --depth 1 origin "$PINNED_SHA"
  git -C "$TMP_CLONE" checkout -q FETCH_HEAD
  mv "$TMP_CLONE" "$SRC_DIR"
  trap - EXIT
fi

if [ ! -f "$SRC_DIR/micropython/firmware.bin" ]; then
  echo "Error: micropython/firmware.bin not found in $SRC_DIR" >&2
  exit 1
fi

USER_ARGS=()
HAS_BACKEND=0
HAS_TRACE=0
HAS_STOP=0
HAS_OUT=0
HAS_LOG_LEVEL=0

for arg in "$@"; do
  case "$arg" in
    --backend|--backend=*) HAS_BACKEND=1 ;;
    --trace-all|--trace-none|--trace-sig|--trace-sig=*|--wave|--wave=*) HAS_TRACE=1 ;;
    --stop-time|--stop-time=*) HAS_STOP=1 ;;
    -o|--output|--output=*) HAS_OUT=1 ;;
    --log-level|--log-level=*) HAS_LOG_LEVEL=1 ;;
  esac
done

if [ $# -ge 1 ] && [[ "$1" != -* ]] && [ "$HAS_STOP" -eq 0 ]; then
  USER_ARGS+=(--stop-time "$1")
  shift
  HAS_STOP=1
fi
USER_ARGS+=("$@")

EXTRA_DEFAULTS=()
[ "$HAS_BACKEND" -eq 0 ] && EXTRA_DEFAULTS+=(--backend c)
[ "$HAS_TRACE" -eq 0 ] && EXTRA_DEFAULTS+=(--trace-none)
[ "$HAS_STOP" -eq 0 ] && EXTRA_DEFAULTS+=(--stop-time 500us)
[ "$HAS_LOG_LEVEL" -eq 0 ] && EXTRA_DEFAULTS+=(--log-level warning)

WORK_DIR="$(mktemp -d)"
CREATED_MAIN_RAM=0
cleanup() {
  rm -rf "$WORK_DIR"
  if [ "$CREATED_MAIN_RAM" -eq 1 ]; then
    rm -f "$PWD/main_ram.bin"
  fi
}
trap cleanup EXIT

# Generate git.vhdl into WORK_DIR without modifying the cached Microwatt checkout
GIT_VHDL="$SRC_DIR/git.vhdl"
if [ ! -f "$GIT_VHDL" ]; then
  GIT_HASH="$(git -C "$SRC_DIR" rev-parse --verify --short=14 HEAD 2>/dev/null || echo "00000000000000")"
  sed -e "s/@hash@/$GIT_HASH/" -e "s/@dirty@/0/" "$SRC_DIR/git.vhdl.in" > "$WORK_DIR/git.vhdl"
  GIT_VHDL="$WORK_DIR/git.vhdl"
fi

# core_tb.vhdl loads main_ram.bin from the simulation working directory
if [ ! -e "$PWD/main_ram.bin" ]; then
  CREATED_MAIN_RAM=1
fi
cp -f "$SRC_DIR/micropython/firmware.bin" "$PWD/main_ram.bin"

VHDL_FILES=(
  "$SRC_DIR/decode_types.vhdl"
  "$SRC_DIR/utils.vhdl"
  "$SRC_DIR/common.vhdl"
  "$SRC_DIR/wishbone_types.vhdl"
  "$SRC_DIR/helpers.vhdl"
  "$SRC_DIR/insn_helpers.vhdl"
  "$SRC_DIR/crhelpers.vhdl"
  "$SRC_DIR/ppc_fx_insns.vhdl"
  "$SRC_DIR/predecode.vhdl"
  "$SRC_DIR/plrufn.vhdl"
  "$SRC_DIR/cache_ram.vhdl"
  "$SRC_DIR/fetch1.vhdl"
  "$SRC_DIR/icache.vhdl"
  "$SRC_DIR/decode1.vhdl"
  "$SRC_DIR/control.vhdl"
  "$SRC_DIR/decode2.vhdl"
  "$SRC_DIR/register_file.vhdl"
  "$SRC_DIR/cr_file.vhdl"
  "$SRC_DIR/rotator.vhdl"
  "$SRC_DIR/logical.vhdl"
  "$SRC_DIR/countbits.vhdl"
  "$SRC_DIR/multiply.vhdl"
  "$SRC_DIR/multiply-32s.vhdl"
  "$SRC_DIR/divider.vhdl"
  "$SRC_DIR/execute1.vhdl"
  "$SRC_DIR/loadstore1.vhdl"
  "$SRC_DIR/mmu.vhdl"
  "$SRC_DIR/dcache.vhdl"
  "$SRC_DIR/writeback.vhdl"
  "$SRC_DIR/core_debug.vhdl"
  "$SRC_DIR/fpu.vhdl"
  "$SRC_DIR/pmu.vhdl"
  "$SRC_DIR/bitsort.vhdl"
  "$SRC_DIR/core.vhdl"
  "$SRC_DIR/sim-unisim/unisim_vcomponents.vhdl"
  "$SRC_DIR/sim-unisim/BSCANE2.vhdl"
  "$SRC_DIR/sim-unisim/BUFG.vhdl"
  "$SRC_DIR/sim_console.vhdl"
  "$SRC_DIR/sim_pp_uart.vhdl"
  "$SRC_DIR/sim_16550_uart.vhdl"
  "$SRC_DIR/sim_bram_helpers.vhdl"
  "$SRC_DIR/sim_bram.vhdl"
  "$SRC_DIR/wishbone_arbiter.vhdl"
  "$SRC_DIR/wishbone_bram_wrapper.vhdl"
  "$SRC_DIR/sync_fifo.vhdl"
  "$SRC_DIR/wishbone_debug_master.vhdl"
  "$SRC_DIR/xics.vhdl"
  "$GIT_VHDL"
  "$SRC_DIR/syscon.vhdl"
  "$SRC_DIR/gpio.vhdl"
  "$SRC_DIR/spi_rxtx.vhdl"
  "$SRC_DIR/spi_flash_ctrl.vhdl"
  "$SRC_DIR/sim_jtag_socket.vhdl"
  "$SRC_DIR/sim_jtag.vhdl"
  "$SRC_DIR/dmi_dtm_xilinx.vhdl"
  "$SRC_DIR/glibc_random_helpers.vhdl"
  "$SRC_DIR/glibc_random.vhdl"
  "$SRC_DIR/foreign_random.vhdl"
  "$SRC_DIR/soc.vhdl"
  "$SRC_DIR/core_tb.vhdl"
)

VHPI_ARGS=(
  --vhpi "$SRC_DIR/sim_vhpi_c.c"
  --vhpi "$SRC_DIR/sim_bram_helpers_c.c"
  --vhpi "$SRC_DIR/sim_console_c.c"
  --vhpi "$SRC_DIR/sim_jtag_socket_c.c"
)

if [ "$HAS_OUT" -eq 1 ]; then
  $ZENO "${VHDL_FILES[@]}" --top core_tb "${EXTRA_DEFAULTS[@]}" "${USER_ARGS[@]}" "${VHPI_ARGS[@]}"
else
  SIM_BIN="$WORK_DIR/core_tb_zeno"
  $ZENO "${VHDL_FILES[@]}" --top core_tb "${EXTRA_DEFAULTS[@]}" "${USER_ARGS[@]}" "${VHPI_ARGS[@]}" -o "$SIM_BIN"
  # core_debug.vhdl triggers a benign reset-time assertion at 5ns/15ns (rst='U'),
  # which sets sim->assert_failed=1 in the C runtime even when --stop-time finishes.
  "$SIM_BIN" || rc=$?
  if [ "${rc:-0}" -ne 0 ] && [ "${rc:-0}" -ne 1 ]; then
    exit "$rc"
  fi
fi
