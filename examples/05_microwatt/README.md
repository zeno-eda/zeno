# Example 05: Microwatt OpenPOWER CPU + MicroPython (`VHPIDIRECT`)

This example demonstrates simulating **Microwatt**, IBM/OpenPOWER's open-source 64-bit POWER ISA CPU core running a prebuilt **MicroPython** firmware image (`micropython/firmware.bin`), using Zeno's compiled C99 backend (`--backend c`) and `VHPIDIRECT` C FFI (`--vhpi`).

No Microwatt source files are bundled with Zeno. On first run, `./run.sh` performs a pinned shallow fetch from upstream [`antonblanchard/microwatt`](https://github.com/antonblanchard/microwatt) into your local user cache.

> **Requirement:** Microwatt uses `VHPIDIRECT` C foreign subprograms (`sim_console_c.c`, `sim_bram_helpers_c.c`, etc.), which requires `--backend c` and a host C99 compiler (`gcc` or `clang`).

---

## Quick Start

```bash
./run.sh
```

By default, `./run.sh` compiles `core_tb` + the 4 VHPI C sources into a temporary native executable and simulates `500us` (`--trace-none --log-level warning`), booting Microwatt's MicroPython console via the simulated UART.

You can pass a duration directly or forward any Zeno CLI flags:

```bash
# Run longer (e.g. 2ms)
./run.sh 2ms

# Show reset-time report/assert notes
./run.sh --stop-time 500us --log-level note

# Emit a standalone executable for repeated runs (note: expects main_ram.bin in CWD)
./run.sh -o ./microwatt_sim
```

---

## Caching & Overrides

- **Cache directory:** `${XDG_CACHE_HOME:-$HOME/.cache}/zeno/examples/microwatt`.
- **Existing local checkout:** Set `MICROWATT_DIR=/path/to/microwatt` to use an already-cloned Microwatt tree without fetching from GitHub.
- **Custom Zeno binary:** Set `ZENO=/path/to/zeno` to test a specific build.

---

## Attribution & License

Microwatt RTL, firmware, and VHPI C helpers fetched by `./run.sh` are copyright IBM Corp. and Microwatt contributors, licensed under **CC-BY 4.0** (see `LICENSE` / `LICENSES/` inside the fetched cache directory, pinned to `antonblanchard/microwatt` commit `f341bed306a9a7281bf65200df8cc1f0a002617d`).
