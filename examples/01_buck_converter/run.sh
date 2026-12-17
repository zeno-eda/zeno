#!/bin/bash
set -e

# Simulate the Buck Converter (200 ns transient)
zeno buck_converter.vhd tb_buck_converter.vhd --top tb_buck_converter --stop-time 200ns

echo "Simulation complete! Waveform written to waveform.fst"
echo "To view in GTKWave: gtkwave waveform.fst"
