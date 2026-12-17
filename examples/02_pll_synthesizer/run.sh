#!/bin/bash
set -e

# Simulate the Phase-Locked Loop (80 ns transient)
zeno pll.vhd tb_pll.vhd --top tb_pll --stop-time 80ns

echo "Simulation complete! Waveform written to waveform.fst"
echo "To view in GTKWave: gtkwave waveform.fst"
