# Example 04: NEORV32 Dual-Core RISC-V SoC

This example demonstrates compiling and simulating the full upstream **NEORV32** RISC-V SoC testbench (`neorv32_tb`, dual-core homogeneous SMP configuration) using Zeno's compiled C99 backend (`--backend c`) or bytecode VM (`--backend vm`).

No NEORV32 source files are bundled with Zeno. On first run, `./run.sh` performs a pinned shallow fetch from upstream [`stnolting/neorv32`](https://github.com/stnolting/neorv32) into your local user cache.

---

## Quick Start

```bash
./run.sh
```

By default, `./run.sh` runs:
- `--backend c` (compiles the elaborated SoC to a native C99 executable — requires `gcc` or `clang`)
- `--trace-none` (disables FST signal dumping for maximum simulation speed)
- `--stop-time 500us`

You can override any option directly on the command line:

```bash
# Run longer to observe more firmware/UART activity
./run.sh --stop-time 2ms

# Emit a reusable native executable for repeated runs
./run.sh -o ./neorv32_sim
./neorv32_sim --stop-time 8ms

# Trace top-level signals to waveform.fst
./run.sh --trace-all --stop-time 50us

# Use the VM backend without a C compiler
./run.sh --backend vm --stop-time 10us
```

---

## Caching & Overrides

- **Cache directory:** `${XDG_CACHE_HOME:-$HOME/.cache}/zeno/examples/neorv32` (keeps system package installs in `/usr/share/doc/` clean and read-only).
- **Existing local checkout:** Set `NEORV32_DIR=/path/to/neorv32` to point at an already-cloned NEORV32 tree without fetching from GitHub.
- **Custom Zeno binary:** Set `ZENO=/path/to/zeno` to test a specific build.

---

## Attribution & License

The NEORV32 RTL and testbench fetched by `./run.sh` are copyright Stephan Nolting and NEORV32 contributors, licensed under the **BSD-3-Clause** license (`stnolting/neorv32` commit `a7f33432745da0aef03391d95d8e56bdbcfda1c9`). See the fetched `LICENSE` file in the cache directory for details.
