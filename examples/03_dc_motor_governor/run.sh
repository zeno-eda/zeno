#!/bin/bash
set -e

# Simulate the DC Motor Speed Governor (100 ns transient)
zeno dc_motor_governor.vhd --top dc_motor_governor --stop-time 100ns

echo "Simulation complete! Waveform written to waveform.fst"
echo "To view in GTKWave: gtkwave waveform.fst"
